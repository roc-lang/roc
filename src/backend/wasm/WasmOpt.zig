//! Z3-verified optimization passes over structured `WasmIR.Func`.
//!
//! Every algebraic and control-flow rewrite implemented here is grounded in
//! formal bitvector proofs in `tools/isle_zig/verify_wasm.py` (rules W1-W8)
//! and preserves all instruction-attached relocations and deferred operands.

const std = @import("std");
const Allocator = std.mem.Allocator;
const WasmIR = @import("WasmIR.zig");
const WasmCertify = @import("WasmCertify.zig");
const WasmSroa = @import("WasmSroa.zig");
const WasmLoopOpt = @import("WasmLoopOpt.zig");
const WasmModule = @import("WasmModule.zig");
const Op = WasmModule.Op;
const ValType = WasmModule.ValType;
const Inst = WasmIR.Inst;

/// Run all `WasmOpt` passes on `func` in place (without module signature resolver).
pub fn optimize(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!void {
    try optimizeWithConfig(allocator, func, null, true);
}

/// Run all `WasmOpt` passes (including `WasmSroa` shadow-stack scalar replacement
/// when `resolver` is provided) on `func` in place.
pub fn optimizeWithResolver(
    allocator: Allocator,
    func: *WasmIR.Func,
    resolver: ?WasmCertify.SigResolver,
) Allocator.Error!void {
    try optimizeWithConfig(allocator, func, resolver, true);
}

/// Run all `WasmOpt` passes with explicit target capability flags on `func` in place.
pub fn optimizeWithConfig(
    allocator: Allocator,
    func: *WasmIR.Func,
    resolver: ?WasmCertify.SigResolver,
    allow_bulk_memory: bool,
) Allocator.Error!void {
    if (func.insts.items.len == 0) return;

    try trimUnreachableTails(allocator, func);
    if (func.local_types.items.len > 256) try compactLocals(allocator, func);
    _ = try propagateScopedConsts(allocator, func);

    // Run a tight 2-round pre-SROA cleanup so huge functions with frame slots do not
    // spend 10-32 full fixpoint rounds before `WasmSroa` replaces their memory traffic.
    // If `WasmSroa` does not trigger and pre-SROA did not converge, finish the remaining
    // rounds immediately so non-SROA functions converge identically.
    const pre_converged = try runCoreFixpointBounded(allocator, func, 2);

    if (try WasmSroa.promoteFrameSlots(allocator, func, resolver)) {
        if (func.local_types.items.len > 256) try compactLocals(allocator, func);
        _ = try propagateScopedConsts(allocator, func);
        _ = try runCoreFixpointBounded(allocator, func, 32);
    } else if (!pre_converged) {
        _ = try runCoreFixpointBounded(allocator, func, 30);
    }

    _ = stripNops(func);
    if (try WasmLoopOpt.optimizeLoops(allocator, func, allow_bulk_memory)) {
        _ = try runCoreFixpointBounded(allocator, func, 32);
    }

    _ = stripNops(func);
    try eliminateUnusedStackFrame(allocator, func);
    try compactLocals(allocator, func);
}

const PassFeatures = struct {
    has_select: bool = false,
    has_if: bool = false,
    has_block: bool = false,
};

fn stripNops(func: *WasmIR.Func) PassFeatures {
    var w: usize = 0;
    var feats: PassFeatures = .{};
    for (func.insts.items) |inst| {
        if (inst == .nop) continue;
        switch (inst) {
            .select => feats.has_select = true,
            .if_then => feats.has_if = true,
            .block => feats.has_block = true,
            .nop,
            .loop,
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
        func.insts.items[w] = inst;
        w += 1;
    }
    func.insts.items.len = w;
    return feats;
}

fn runCoreFixpointBounded(allocator: Allocator, func: *WasmIR.Func, max_rounds: usize) Allocator.Error!bool {
    var feats = stripNops(func);
    var round: usize = 0;
    while (round < max_rounds) : (round += 1) {
        var changed = false;
        if (try propagateScopedConsts(allocator, func)) changed = true;

        // Converge cheap linear passes before running structural/liveness passes.
        var lin_iter: usize = 0;
        while (lin_iter < 4) : (lin_iter += 1) {
            var lin_changed = false;
            if (try propagateIntraBlock(allocator, func)) lin_changed = true;
            if (feats.has_select) {
                if (try elimRedundantSelectLoads(allocator, func)) lin_changed = true;
            }
            if (try eliminateIntraBlockDeadStores(allocator, func)) lin_changed = true;
            if (try peepholePass(allocator, func)) lin_changed = true;
            feats = stripNops(func);
            if (!lin_changed) break;
            changed = true;
        }

        if (feats.has_if or feats.has_block) {
            if (try foldDiamondsToSelect(allocator, func)) changed = true;
        }
        if (feats.has_if) {
            if (try hoistCommonIfElseTail(allocator, func)) changed = true;
        }
        if (feats.has_block or feats.has_if) {
            if (try elimTrivialBlocks(allocator, func)) changed = true;
        }
        if (try eliminateDeadWritesLiveness(allocator, func)) changed = true;
        if (try eliminateDeadLocalWrites(allocator, func)) changed = true;
        feats = stripNops(func);
        if (!changed) return true;
    }
    return false;
}

/// Scoped whole-function constant propagation for single-definition non-parameter
/// locals assigned a constant. Tracks lexical `block`/`loop`/`if`/`else`/`end`
/// scopes forward: whenever a single-def local `dst` (`write_counts[dst] == 1`)
/// is written with a plain constant `C`, every subsequent `local.get dst` inside
/// that lexical scope (and any nested `block`/`if`/`else`/`loop` within it) is
/// strictly dominated by `dst = C` and cannot observe any other value.
fn propagateScopedConsts(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const n_locals = func.local_types.items.len;
    if (n_locals <= func.param_count) return false;

    const write_counts = try allocator.alloc(u32, n_locals);
    defer allocator.free(write_counts);
    @memset(write_counts, 0);
    for (0..func.param_count) |p| write_counts[p] = 2;

    const read_counts = try countLocalReads(allocator, func);
    defer allocator.free(read_counts);

    for (func.insts.items) |inst| {
        switch (inst) {
            .local_set => |loc| write_counts[loc] +|= 1,
            .local_tee => |loc| write_counts[loc] +|= 1,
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

    const active_const = try allocator.alloc(KnownLocalVal, n_locals);
    defer allocator.free(active_const);
    @memset(active_const, .unknown);

    var undo_log: std.ArrayList(u32) = .empty;
    defer undo_log.deinit(allocator);
    var scope_marks: std.ArrayList(usize) = .empty;
    defer scope_marks.deinit(allocator);

    var changed = false;
    const insts = func.insts.items;
    for (insts, 0..) |*inst_ptr, idx| {
        switch (inst_ptr.*) {
            .block, .loop, .if_then => {
                try scope_marks.append(allocator, undo_log.items.len);
            },
            .else_branch => {
                if (scope_marks.items.len > 0) {
                    const mark = scope_marks.items[scope_marks.items.len - 1];
                    while (undo_log.items.len > mark) {
                        active_const[undo_log.pop().?] = .unknown;
                    }
                }
            },
            .end => {
                if (scope_marks.items.len > 0) {
                    const mark = scope_marks.pop().?;
                    while (undo_log.items.len > mark) {
                        active_const[undo_log.pop().?] = .unknown;
                    }
                }
            },
            .local_get => |loc| {
                switch (active_const[loc]) {
                    .unknown, .copy_of => {},
                    .i32_c => |v| {
                        inst_ptr.* = .{ .i32_const = .{ .value = v } };
                        changed = true;
                    },
                    .i64_c => |v| {
                        inst_ptr.* = .{ .i64_const = v };
                        changed = true;
                    },
                }
            },
            .local_set, .local_tee => |dst| {
                if (dst >= func.param_count and write_counts[dst] == 1 and idx > 0) {
                    const prev = insts[idx - 1];
                    if (isPlainI32Const(prev)) |v| {
                        if (shouldPropagateI32Const(v, read_counts[dst])) {
                            active_const[dst] = .{ .i32_c = v };
                            try undo_log.append(allocator, dst);
                        }
                    } else if (prev == .i64_const) {
                        if (shouldPropagateI64Const(prev.i64_const, read_counts[dst])) {
                            active_const[dst] = .{ .i64_c = prev.i64_const };
                            try undo_log.append(allocator, dst);
                        }
                    }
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
    return changed;
}

/// Eliminate intra-block dead local stores (`local.set x` followed by another
/// `local.set x` or `local.tee x` in the same straight-line block with no
/// intervening `local.get x`). Converts dead `local.set x` to `drop` and
/// deletes dead `local.tee x`.
fn eliminateIntraBlockDeadStores(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const n_locals = func.local_types.items.len;
    if (n_locals == 0) return false;

    // Index of the most recent unread write to each local in the current straight-line block.
    const pending_write = try allocator.alloc(?usize, n_locals);
    defer allocator.free(pending_write);
    @memset(pending_write, null);

    var changed = false;
    const insts = func.insts.items;
    for (insts, 0..) |inst, idx| {
        if (isControlBoundary(inst)) {
            @memset(pending_write, null);
            continue;
        }
        switch (inst) {
            .local_get => |loc| {
                pending_write[loc] = null;
            },
            .local_set, .local_tee => |loc| {
                if (pending_write[loc]) |prev_idx| {
                    if (insts[prev_idx] == .local_set) {
                        insts[prev_idx] = .drop;
                    } else if (insts[prev_idx] == .local_tee) {
                        insts[prev_idx] = .nop;
                    } else {
                        unreachable; // pending_write only records local_set/local_tee indices
                    }
                    changed = true;
                }
                pending_write[loc] = idx;
            },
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
    return changed;
}

fn isControlBoundary(inst: Inst) bool {
    return switch (inst) {
        .block, .loop, .if_then, .else_branch, .end, .br, .br_if, .br_table, .ret, .unreachable_op => true,
        .nop,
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
        => false,
    };
}

fn isPlainI32Const(inst: Inst) ?i32 {
    if (inst != .i32_const) return null;
    if (inst.i32_const.reloc != null or inst.i32_const.deferred != null) return null;
    return inst.i32_const.value;
}

fn isPowerOfTwoU32(v: u32) bool {
    return v != 0 and (v & (v - 1)) == 0;
}

fn isPowerOfTwoU64(v: u64) bool {
    return v != 0 and (v & (v - 1)) == 0;
}

fn countLocalReads(allocator: Allocator, func: *const WasmIR.Func) Allocator.Error![]u32 {
    const counts = try allocator.alloc(u32, func.local_types.items.len);
    @memset(counts, 0);
    for (func.insts.items) |inst| {
        if (inst == .local_get) {
            counts[inst.local_get] +|= 1;
        }
    }
    return counts;
}

/// Remove unreachable instructions immediately following unconditional transfers
/// (`unreachable`, `br`, `br_table`, `return`) up to the enclosing `else`/`end`.
fn trimUnreachableTails(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!void {
    var out: std.ArrayList(Inst) = .empty;
    defer out.deinit(allocator);
    try out.ensureTotalCapacity(allocator, func.insts.items.len);

    var skipping = false;
    var skip_depth: usize = 0;

    for (func.insts.items) |inst| {
        if (skipping) {
            switch (inst) {
                .block, .loop, .if_then => {
                    skip_depth += 1;
                },
                .else_branch => {
                    if (skip_depth == 0) {
                        skipping = false;
                        out.appendAssumeCapacity(inst);
                    }
                },
                .end => {
                    if (skip_depth == 0) {
                        skipping = false;
                        out.appendAssumeCapacity(inst);
                    } else {
                        skip_depth -= 1;
                    }
                },
                .unreachable_op,
                .nop,
                .br,
                .br_if,
                .br_table,
                .ret,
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
            continue;
        }

        if (inst == .nop) continue;
        out.appendAssumeCapacity(inst);
        switch (inst) {
            .unreachable_op, .br, .br_table, .ret => {
                skipping = true;
                skip_depth = 0;
            },
            .nop,
            .block,
            .loop,
            .if_then,
            .else_branch,
            .end,
            .br_if,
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

    func.insts.clearRetainingCapacity();
    try func.insts.appendSlice(allocator, out.items);
}

const KnownLocalVal = union(enum) {
    unknown,
    copy_of: u32,
    i32_c: i32,
    i64_c: i64,
};

fn shouldPropagateI32Const(val: i32, uses: u32) bool {
    if (uses <= 1) return true;
    if (val >= -8192 and val <= 8191) return true;
    const u: u32 = @bitCast(val);
    return isPowerOfTwoU32(u) or (u != std.math.maxInt(u32) and isPowerOfTwoU32(u + 1));
}

fn shouldPropagateI64Const(val: i64, uses: u32) bool {
    if (uses <= 1) return true;
    if (val >= -8192 and val <= 8191) return true;
    const u: u64 = @bitCast(val);
    return isPowerOfTwoU64(u) or (u != std.math.maxInt(u64) and isPowerOfTwoU64(u + 1));
}

/// Returns the `end` PC if `insts[if_pc]` is a flat, trap-only `if void { ...; (unreachable|ret) } end`
/// with no `else` branch and no nested control flow (so any execution reaching past `end`
/// provably bypassed the `if` body and preserved every local's pre-`if` value).
fn matchFlatTrapOnlyIf(insts: []const Inst, if_pc: usize) ?usize {
    if (insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;
    const limit = @min(insts.len, if_pc + 28);
    var k = if_pc + 1;
    while (k < limit) : (k += 1) {
        switch (insts[k]) {
            .block, .loop, .if_then, .else_branch, .br, .br_if, .br_table => return null,
            .end => {
                if (k > if_pc + 1 and (insts[k - 1] == .unreachable_op or insts[k - 1] == .ret)) {
                    return k;
                }
                return null;
            },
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
    return null;
}

/// Match a flat branchless void `if` or `if/else` containing no nested control
/// flow or branches (e.g. `if (idx < len) { store }`), returning its matching `.end`.
fn matchFlatBranchlessVoidIf(insts: []const Inst, if_pc: usize) ?usize {
    if (if_pc >= insts.len or insts[if_pc] != .if_then or insts[if_pc].if_then != .void) return null;
    const limit = @min(insts.len, if_pc + 64);
    var p = if_pc + 1;
    while (p < limit) : (p += 1) {
        switch (insts[p]) {
            .block, .loop, .if_then, .br, .br_if, .br_table, .ret, .unreachable_op => return null,
            .end => return p,
            .else_branch,
            .nop,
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
    return null;
}

/// Straight-line (intra-block) local copy, constant, and `i64.extend_i32_u` CSE
/// propagation. Clears all tracked facts at control-flow boundaries except flat
/// trap-only `if` guards (whose body never falls through past `end`) and flat
/// branchless void `if`/`if-else` (invalidating any written local), and
/// invalidates aliases on every local write.
fn propagateIntraBlock(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const n_locals = func.local_types.items.len;
    if (n_locals == 0) return false;

    const read_counts = try countLocalReads(allocator, func);
    defer allocator.free(read_counts);

    const known = try allocator.alloc(KnownLocalVal, n_locals);
    defer allocator.free(known);
    @memset(known, .unknown);

    const is_bool = try allocator.alloc(bool, n_locals);
    defer allocator.free(is_bool);
    @memset(is_bool, false);

    const ZextEntry = struct {
        src: u32 = 0,
        dst: u32 = 0,
        valid: bool = false,
    };
    var zext_cache: [4]ZextEntry = @splat(.{});
    var zext_next: usize = 0;

    var changed = false;
    const insts = func.insts.items;
    var idx: usize = 0;
    while (idx < insts.len) : (idx += 1) {
        const inst_ptr = &insts[idx];
        const inst = inst_ptr.*;
        if (inst == .if_then) {
            if (matchFlatTrapOnlyIf(insts, idx)) |end_pc| {
                idx = end_pc;
                continue;
            }
            if (matchFlatBranchlessVoidIf(insts, idx)) |end_pc| {
                // Invalidate any `known`/`is_bool`/`zext_cache` entry written or aliased to a write inside the `if`/`else`.
                for (insts[idx + 1 .. end_pc]) |sub| {
                    const w_opt: ?u32 = if (sub == .local_set)
                        sub.local_set
                    else if (sub == .local_tee)
                        sub.local_tee
                    else
                        null;
                    if (w_opt) |w| {
                        known[w] = .unknown;
                        is_bool[w] = false;
                        for (known) |*entry| {
                            if (entry.* == .copy_of and entry.copy_of == w) {
                                entry.* = .unknown;
                            }
                        }
                        for (&zext_cache) |*ze| {
                            if (ze.valid and (ze.src == w or ze.dst == w)) ze.valid = false;
                        }
                    }
                }
                // Propagate remaining `if`-invariant aliases/constants/zext inside the flat body.
                var sub_i = idx + 1;
                while (sub_i < end_pc) : (sub_i += 1) {
                    if (insts[sub_i] == .local_get) {
                        var loc = insts[sub_i].local_get;
                        switch (known[loc]) {
                            .unknown => {},
                            .copy_of => |src| {
                                insts[sub_i] = .{ .local_get = src };
                                loc = src;
                                changed = true;
                            },
                            .i32_c => |v| {
                                if (shouldPropagateI32Const(v, read_counts[loc])) {
                                    insts[sub_i] = .{ .i32_const = .{ .value = v } };
                                    changed = true;
                                    continue;
                                }
                            },
                            .i64_c => |v| {
                                if (shouldPropagateI64Const(v, read_counts[loc])) {
                                    insts[sub_i] = .{ .i64_const = v };
                                    changed = true;
                                    continue;
                                }
                            },
                        }
                        if (sub_i + 1 < end_pc and insts[sub_i + 1] == .simple and insts[sub_i + 1].simple == Op.i64_extend_i32_u) {
                            for (zext_cache) |ze| {
                                if (ze.valid and ze.src == loc) {
                                    insts[sub_i] = .nop;
                                    insts[sub_i + 1] = .{ .local_get = ze.dst };
                                    changed = true;
                                    sub_i += 1;
                                    break;
                                }
                            }
                        }
                    }
                }
                idx = end_pc;
                continue;
            }
        }
        if (isControlBoundary(inst)) {
            @memset(known, .unknown);
            @memset(is_bool, false);
            for (&zext_cache) |*ze| ze.valid = false;
            continue;
        }
        switch (inst) {
            .local_get => |orig_loc| {
                var loc = orig_loc;
                if (is_bool[loc] and idx + 2 < insts.len and
                    insts[idx + 1] == .simple and insts[idx + 1].simple == Op.i32_eqz and
                    insts[idx + 2] == .simple and insts[idx + 2].simple == Op.i32_eqz)
                {
                    insts[idx + 1] = .nop;
                    insts[idx + 2] = .nop;
                    changed = true;
                }
                var replaced_with_const = false;
                switch (known[loc]) {
                    .unknown => {},
                    .copy_of => |src| {
                        inst_ptr.* = .{ .local_get = src };
                        loc = src;
                        changed = true;
                    },
                    .i32_c => |v| {
                        if (shouldPropagateI32Const(v, read_counts[loc])) {
                            inst_ptr.* = .{ .i32_const = .{ .value = v } };
                            replaced_with_const = true;
                            changed = true;
                        }
                    },
                    .i64_c => |v| {
                        if (shouldPropagateI64Const(v, read_counts[loc])) {
                            inst_ptr.* = .{ .i64_const = v };
                            replaced_with_const = true;
                            changed = true;
                        }
                    },
                }
                if (!replaced_with_const and idx + 1 < insts.len and
                    insts[idx + 1] == .simple and insts[idx + 1].simple == Op.i64_extend_i32_u)
                {
                    for (zext_cache) |ze| {
                        if (ze.valid and ze.src == loc) {
                            insts[idx] = .nop;
                            insts[idx + 1] = .{ .local_get = ze.dst };
                            changed = true;
                            break;
                        }
                    }
                }
            },
            .local_set, .local_tee => |dst| {
                const new_zext_src: ?u32 = if (idx >= 2 and
                    insts[idx - 2] == .local_get and
                    insts[idx - 1] == .simple and insts[idx - 1].simple == Op.i64_extend_i32_u and
                    insts[idx - 2].local_get != dst)
                    insts[idx - 2].local_get
                else
                    null;

                var dst_is_bool = false;
                if (idx > 0) {
                    const prev = insts[idx - 1];
                    if (prev.isI32BoolCmp()) {
                        dst_is_bool = true;
                    } else if (prev == .local_get) {
                        dst_is_bool = is_bool[prev.local_get];
                    } else if (isPlainI32Const(prev)) |v| {
                        dst_is_bool = (v == 0 or v == 1);
                    } else if (prev == .select) {
                        dst_is_bool = isSelectResultBool(insts[0..idx], is_bool);
                    }
                }
                is_bool[dst] = dst_is_bool;
                const prev_val: KnownLocalVal = if (idx > 0) blk: {
                    const prev = insts[idx - 1];
                    if (prev == .local_get) {
                        const src = prev.local_get;
                        if (src != dst) {
                            break :blk switch (known[src]) {
                                .unknown => .{ .copy_of = src },
                                .copy_of => |root| if (root != dst) .{ .copy_of = root } else .unknown,
                                .i32_c => |v| .{ .i32_c = v },
                                .i64_c => |v| .{ .i64_c = v },
                            };
                        }
                    } else if (isPlainI32Const(prev)) |v| {
                        break :blk .{ .i32_c = v };
                    } else if (prev == .i64_const) {
                        break :blk .{ .i64_c = prev.i64_const };
                    }
                    break :blk .unknown;
                } else .unknown;

                // Invalidate any local whose tracked alias or zext cache depended on `dst`.
                for (known) |*entry| {
                    if (entry.* == .copy_of and entry.copy_of == dst) {
                        entry.* = .unknown;
                    }
                }
                for (&zext_cache) |*ze| {
                    if (ze.valid and (ze.src == dst or ze.dst == dst)) ze.valid = false;
                }
                known[dst] = prev_val;
                if (new_zext_src) |zsrc| {
                    var placed = false;
                    for (&zext_cache) |*ze| {
                        if (ze.valid and ze.src == zsrc) {
                            ze.dst = dst;
                            placed = true;
                            break;
                        }
                    }
                    if (!placed) {
                        zext_cache[zext_next] = .{ .src = zsrc, .dst = dst, .valid = true };
                        zext_next = (zext_next + 1) % zext_cache.len;
                    }
                }
            },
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
    return changed;
}

/// Peephole pass implementing Z3-verified rules W2, W4, W5 and stack-tree local
/// forwarding (`local.set; local.get` -> `nop` / `local.tee`).
fn peepholePass(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const read_counts = try countLocalReads(allocator, func);
    defer allocator.free(read_counts);

    var out: std.ArrayList(Inst) = .empty;
    defer out.deinit(allocator);
    try out.ensureTotalCapacity(allocator, func.insts.items.len);

    var changed = false;
    const src = func.insts.items;
    var i: usize = 0;

    while (i < src.len) {
        // Pattern: 11-inst LIR-local rotate (Z3 W4):
        // (local.get|local.tee) x; const k; shr_u/shl; local.set t1;
        // local.get x; const (W-k); shl/shr_u; local.set t2;
        // local.get t1/t2; local.get t2/t1; or/xor
        if (i + 11 <= src.len) {
            if (matchLocalRotate11(src[i .. i + 11], src[i + 11 ..], read_counts)) |rot| {
                out.appendAssumeCapacity(rot.first_inst);
                out.appendAssumeCapacity(rot.shift_const);
                out.appendAssumeCapacity(.{ .simple = rot.rot_op });
                i += 11;
                changed = true;
                continue;
            }
        }
        // Pattern: 9-inst half-forwarded rotate (Z3 W4):
        // (local.get|local.tee) x; const k; shr_u/shl; local.set t1;
        // local.get x; const (W-k); shl/shr_u;
        // local.get t1; or/xor
        if (i + 9 <= src.len) {
            if (matchLocalRotate9(src[i .. i + 9], src[i + 9 ..], read_counts)) |rot| {
                out.appendAssumeCapacity(rot.first_inst);
                out.appendAssumeCapacity(rot.shift_const);
                out.appendAssumeCapacity(.{ .simple = rot.rot_op });
                i += 9;
                changed = true;
                continue;
            }
        }

        const cur = src[i];
        i += 1;
        if (cur == .nop) {
            changed = true;
            continue;
        }
        out.appendAssumeCapacity(cur);

        // Apply suffix reductions on `out.items` until quiescent.
        while (reduceSuffix(&out, src[i..], read_counts)) {
            changed = true;
        }
    }

    if (changed) {
        func.insts.clearRetainingCapacity();
        try func.insts.appendSlice(allocator, out.items);
    }
    return changed;
}

const RotateMatch = struct {
    first_inst: Inst,
    shift_const: Inst,
    rot_op: u8,
};

fn rotateFirstLocal(inst: Inst) ?u32 {
    if (inst == .local_get) return inst.local_get;
    if (inst == .local_tee) return inst.local_tee;
    return null;
}

fn classifyRotatePair(
    is_i64: bool,
    op1: u8,
    k1: u64,
    op2: u8,
    k2: u64,
    comb: u8,
) ?struct { shift: u64, rot_op: u8 } {
    const width: u64 = if (is_i64) 64 else 32;
    const shr_op: u8 = if (is_i64) Op.i64_shr_u else Op.i32_shr_u;
    const shl_op: u8 = if (is_i64) Op.i64_shl else Op.i32_shl;
    const or_op: u8 = if (is_i64) Op.i64_or else Op.i32_or;
    const xor_op: u8 = if (is_i64) Op.i64_xor else Op.i32_xor;
    if (comb != or_op and comb != xor_op) return null;
    if (k1 == 0 or k1 >= width or k2 == 0 or k2 >= width) return null;
    if (k1 + k2 != width) return null;
    if (op1 == shr_op and op2 == shl_op) {
        return .{ .shift = k1, .rot_op = if (is_i64) Op.i64_rotr else Op.i32_rotr };
    }
    if (op1 == shl_op and op2 == shr_op) {
        return .{ .shift = k1, .rot_op = if (is_i64) Op.i64_rotl else Op.i32_rotl };
    }
    return null;
}

fn matchConstShift(inst: Inst) ?struct { is_i64: bool, k: u64 } {
    if (isPlainI32Const(inst)) |v| {
        if (v > 0 and v < 32) return .{ .is_i64 = false, .k = @intCast(v) };
    } else if (inst == .i64_const) {
        const v = inst.i64_const;
        if (v > 0 and v < 64) return .{ .is_i64 = true, .k = @intCast(v) };
    }
    return null;
}

/// Exact straight-line forward liveness check: returns `true` iff `loc` is
/// provably overwritten (or function returns/traps) before any subsequent read
/// of `loc` within the current straight-line basic block.
fn isLocalDeadAfter(rest: []const Inst, loc: u32) bool {
    for (rest) |inst| {
        switch (inst) {
            .local_get => |l| if (l == loc) return false,
            .local_set, .local_tee => |l| if (l == loc) return true,
            .ret, .unreachable_op => return true,
            .block, .loop, .if_then, .else_branch, .end, .br, .br_if, .br_table => return false,
            .nop,
            .call,
            .call_indirect,
            .drop,
            .select,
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

fn matchLocalRotate11(win: []const Inst, rest: []const Inst, read_counts: []const u32) ?RotateMatch {
    const x = rotateFirstLocal(win[0]) orelse return null;
    if (win[4] != .local_get or win[4].local_get != x) return null;
    if (win[2] != .simple or win[6] != .simple or win[10] != .simple) return null;
    if (win[3] != .local_set or win[7] != .local_set) return null;
    const t1 = win[3].local_set;
    const t2 = win[7].local_set;
    if (t1 == x or t2 == x or t1 == t2) return null;
    if (read_counts[t1] != 1 and !isLocalDeadAfter(rest, t1)) return null;
    if (read_counts[t2] != 1 and !isLocalDeadAfter(rest, t2)) return null;
    if (win[8] != .local_get or win[9] != .local_get) return null;
    const g1 = win[8].local_get;
    const g2 = win[9].local_get;
    if (!((g1 == t1 and g2 == t2) or (g1 == t2 and g2 == t1))) return null;
    const c1 = matchConstShift(win[1]) orelse return null;
    const c2 = matchConstShift(win[5]) orelse return null;
    if (c1.is_i64 != c2.is_i64) return null;
    const res = classifyRotatePair(c1.is_i64, win[2].simple, c1.k, win[6].simple, c2.k, win[10].simple) orelse return null;
    return .{
        .first_inst = win[0],
        .shift_const = if (c1.is_i64) .{ .i64_const = @intCast(res.shift) } else .{ .i32_const = .{ .value = @intCast(res.shift) } },
        .rot_op = res.rot_op,
    };
}

fn matchLocalRotate9(win: []const Inst, rest: []const Inst, read_counts: []const u32) ?RotateMatch {
    const x = rotateFirstLocal(win[0]) orelse return null;
    if (win[4] != .local_get or win[4].local_get != x) return null;
    if (win[2] != .simple or win[6] != .simple or win[8] != .simple) return null;
    if (win[3] != .local_set or win[7] != .local_get) return null;
    const t1 = win[3].local_set;
    if (t1 == x or win[7].local_get != t1) return null;
    if (read_counts[t1] != 1 and !isLocalDeadAfter(rest, t1)) return null;
    const c1 = matchConstShift(win[1]) orelse return null;
    const c2 = matchConstShift(win[5]) orelse return null;
    if (c1.is_i64 != c2.is_i64) return null;
    const res = classifyRotatePair(c1.is_i64, win[2].simple, c1.k, win[6].simple, c2.k, win[8].simple) orelse return null;
    return .{
        .first_inst = win[0],
        .shift_const = if (c1.is_i64) .{ .i64_const = @intCast(res.shift) } else .{ .i32_const = .{ .value = @intCast(res.shift) } },
        .rot_op = res.rot_op,
    };
}

fn reduceSuffix(out: *std.ArrayList(Inst), rest: []const Inst, read_counts: []const u32) bool {
    const n = out.items.len;
    if (n == 0) return false;
    const items = out.items;

    // Z3 W29: Even-plus-one unsigned overflow-freedom:
    //   `i64.const 1; i64.shl; local.tee t; i64.const 1; i64.add; local.tee dst; local.get t; i64.lt_u`
    //   -> `i64.const 1; i64.shl; local.tee t; i64.const 1; i64.or; local.set dst; i32.const 0`
    // Because `(x << 1)` is always even (LSB = 0), `(x << 1) + 1 == (x << 1) | 1` never wraps `u64`.
    if (n >= 8) {
        const w = items[n - 8 .. n];
        if (w[0] == .i64_const and w[0].i64_const == 1 and
            w[1] == .simple and w[1].simple == Op.i64_shl and
            w[2] == .local_tee and
            w[3] == .i64_const and w[3].i64_const == 1 and
            w[4] == .simple and w[4].simple == Op.i64_add and
            w[5] == .local_tee and
            w[6] == .local_get and w[6].local_get == w[2].local_tee and
            w[7] == .simple and w[7].simple == Op.i64_lt_u)
        {
            const dst = w[5].local_tee;
            items[n - 4] = .{ .simple = Op.i64_or };
            items[n - 3] = .{ .local_set = dst };
            items[n - 2] = .{ .i32_const = .{ .value = 0 } };
            out.items.len = n - 1;
            return true;
        }
    }

    // 7-inst stack-form rotate (Z3 W4):
    // (local.get|local.tee) x; const k; shr_u/shl; local.get x; const (W-k); shl/shr_u; or/xor
    if (n >= 7) {
        const w = items[n - 7 .. n];
        if (rotateFirstLocal(w[0])) |x| {
            if (w[3] == .local_get and w[3].local_get == x and
                w[2] == .simple and w[5] == .simple and w[6] == .simple)
            {
                if (matchConstShift(w[1])) |c1| {
                    if (matchConstShift(w[4])) |c2| {
                        if (c1.is_i64 == c2.is_i64) {
                            if (classifyRotatePair(c1.is_i64, w[2].simple, c1.k, w[5].simple, c2.k, w[6].simple)) |res| {
                                items[n - 7] = w[0];
                                items[n - 6] = if (c1.is_i64) .{ .i64_const = @intCast(res.shift) } else .{ .i32_const = .{ .value = @intCast(res.shift) } };
                                items[n - 5] = .{ .simple = res.rot_op };
                                out.items.len = n - 4;
                                return true;
                            }
                        }
                    }
                }
            }
        }
    }

    // SROA `drop`-past-`local.set` cleanup rules:
    // `WasmSroa` replaces `addr; val; store` with `addr; val; local.set $dst; drop`.
    // Clean up `addr` across any 1-to-3-instruction single-push `val` (including `leaf; mem_load`,
    // `leaf; pure_unop`, `leaf; leaf; pure_binop`), plus `local.tee X; drop -> local.set X`.
    if (n >= 2 and items[n - 1] == .drop and items[n - 2] == .local_tee) {
        const tee_loc = items[n - 2].local_tee;
        items[n - 2] = .{ .local_set = tee_loc };
        out.items.len = n - 1;
        return true;
    }

    if (n >= 4 and items[n - 1] == .drop and items[n - 2] == .local_set) {
        if (matchSinglePushValLen(items[0 .. n - 2])) |val_len| {
            const val_start = n - 2 - val_len;
            const addr_slice = items[0..val_start];
            const alen = addr_slice.len;

            // Case 1: `addr` ends with `local.tee $t` -> convert to `local.set $t` and remove `drop`.
            // Safe for ANY single-push `val` (including trapping `mem_load`) because `$t` is written
            // at the exact same program point before `val` executes.
            if (alen >= 1 and addr_slice[alen - 1] == .local_tee) {
                const tee_loc = addr_slice[alen - 1].local_tee;
                items[alen - 1] = .{ .local_set = tee_loc };
                out.items.len = n - 1;
                return true;
            }

            // Case 2: pure `addr` (`leaf; leaf; pure_binop` | `leaf; pure_unop` | `leaf`) ->
            // delete `addr` and `drop` by shifting `val; local.set $dst` down.
            const pure_addr_len: usize = blk: {
                if (alen >= 3 and addr_slice[alen - 1] == .simple and
                    isPureNonTrappingBinop(addr_slice[alen - 1].simple) and
                    addr_slice[alen - 2].isPureZeroPopPush() and
                    addr_slice[alen - 3].isPureZeroPopPush())
                {
                    break :blk 3;
                }
                if (alen >= 2 and addr_slice[alen - 1] == .simple and
                    isPureNonTrappingUnop(addr_slice[alen - 1].simple) and
                    addr_slice[alen - 2].isPureZeroPopPush())
                {
                    break :blk 2;
                }
                if (alen >= 1 and addr_slice[alen - 1].isPureZeroPopPush()) {
                    break :blk 1;
                }
                break :blk 0;
            };
            if (pure_addr_len > 0) {
                const dst_start = val_start - pure_addr_len;
                const move_len = val_len + 1; // `val` + `local.set $dst`
                std.mem.copyForwards(Inst, items[dst_start .. dst_start + move_len], items[val_start .. val_start + move_len]);
                out.items.len = dst_start + move_len;
                return true;
            }
        }
    }

    // 4-inst pure binop into `drop`: leaf; leaf; pure_binop; drop -> nop
    // (cleans up dead `$fp + off; drop` address expressions left by `WasmSroa`).
    if (n >= 4 and items[n - 1] == .drop and items[n - 2] == .simple and
        items[n - 3].isPureZeroPopPush() and items[n - 4].isPureZeroPopPush() and
        isPureNonTrappingBinop(items[n - 2].simple))
    {
        out.items.len = n - 4;
        return true;
    }

    // Pure `select(A, B, i32.eqz(C)) -> select(B, A, C)` (flips negated select condition).
    if (n >= 5 and items[n - 1] == .select and
        items[n - 2] == .simple and items[n - 2].simple == Op.i32_eqz and
        items[n - 3].isPureZeroPopPush())
    {
        const cond_i = items[n - 3];
        if (items[n - 4].isPureZeroPopPush() and items[n - 5].isPureZeroPopPush()) {
            const a = items[n - 5];
            const b = items[n - 4];
            items[n - 5] = b;
            items[n - 4] = a;
            items[n - 3] = cond_i;
            items[n - 2] = .select;
            out.items.len = n - 1;
            return true;
        }
        if (n >= 9 and
            items[n - 4] == .simple and isPureNonTrappingBinop(items[n - 4].simple) and
            items[n - 5].isPureZeroPopPush() and items[n - 6].isPureZeroPopPush() and
            items[n - 7] == .simple and isPureNonTrappingBinop(items[n - 7].simple) and
            items[n - 8].isPureZeroPopPush() and items[n - 9].isPureZeroPopPush())
        {
            const a0 = items[n - 9];
            const a1 = items[n - 8];
            const a2 = items[n - 7];
            items[n - 9] = items[n - 6];
            items[n - 8] = items[n - 5];
            items[n - 7] = items[n - 4];
            items[n - 6] = a0;
            items[n - 5] = a1;
            items[n - 4] = a2;
            items[n - 3] = cond_i;
            items[n - 2] = .select;
            out.items.len = n - 1;
            return true;
        }
        if (n >= 8 and items[n - 4].isPureZeroPopPush() and items[n - 5] == .select and
            items[n - 6].isPureZeroPopPush() and items[n - 7].isPureZeroPopPush() and items[n - 8].isPureZeroPopPush())
        {
            const d = items[n - 4];
            const s0 = items[n - 8];
            const s1 = items[n - 7];
            const s2 = items[n - 6];
            items[n - 8] = d;
            items[n - 7] = s0;
            items[n - 6] = s1;
            items[n - 5] = s2;
            items[n - 4] = .select;
            items[n - 3] = cond_i;
            items[n - 2] = .select;
            out.items.len = n - 1;
            return true;
        }
        if (n >= 8 and items[n - 4] == .select and
            items[n - 5].isPureZeroPopPush() and items[n - 6].isPureZeroPopPush() and
            items[n - 7].isPureZeroPopPush() and items[n - 8].isPureZeroPopPush())
        {
            const d = items[n - 8];
            items[n - 8] = items[n - 7];
            items[n - 7] = items[n - 6];
            items[n - 6] = items[n - 5];
            items[n - 5] = .select;
            items[n - 4] = d;
            items[n - 3] = cond_i;
            items[n - 2] = .select;
            out.items.len = n - 1;
            return true;
        }
    }

    // Z3 W31: `if void { br A } else { br B } end` -> `br_if` / `br` / `drop`,
    // handling `br 0` fallthrough arms and flipping `A == 1` to `i32.eqz; br_if (B - 1); br 0`.
    if (n >= 5 and items[n - 5] == .if_then and items[n - 5].if_then == .void and
        items[n - 4] == .br and
        items[n - 3] == .else_branch and
        items[n - 2] == .br and
        items[n - 1] == .end)
    {
        const a_d = items[n - 4].br;
        const b_d = items[n - 2].br;
        if (a_d == 0 and b_d == 0) {
            items[n - 5] = .drop;
            out.items.len = n - 4;
            return true;
        }
        if (a_d == 0 and b_d >= 1) {
            items[n - 5] = .{ .simple = Op.i32_eqz };
            items[n - 4] = .{ .br_if = b_d - 1 };
            out.items.len = n - 3;
            return true;
        }
        if (a_d >= 1 and b_d == 0) {
            items[n - 5] = .{ .br_if = a_d - 1 };
            out.items.len = n - 4;
            return true;
        }
        if (a_d == b_d) {
            items[n - 5] = .drop;
            items[n - 4] = .{ .br = a_d - 1 };
            out.items.len = n - 3;
            return true;
        }
        if (a_d == 1 and b_d >= 2) {
            items[n - 5] = .{ .simple = Op.i32_eqz };
            items[n - 4] = .{ .br_if = b_d - 1 };
            items[n - 3] = .{ .br = 0 };
            out.items.len = n - 2;
            return true;
        }
        items[n - 5] = .{ .br_if = a_d - 1 };
        items[n - 4] = .{ .br = b_d - 1 };
        out.items.len = n - 3;
        return true;
    }

    // Z3 W31: `if void {} else { br B } end` -> `drop` (B == 0) or `i32.eqz; br_if (B - 1)` (B >= 1)
    if (n >= 4 and items[n - 4] == .if_then and items[n - 4].if_then == .void and
        items[n - 3] == .else_branch and items[n - 2] == .br and items[n - 1] == .end)
    {
        const b_d = items[n - 2].br;
        if (b_d == 0) {
            items[n - 4] = .drop;
            out.items.len = n - 3;
        } else {
            items[n - 4] = .{ .simple = Op.i32_eqz };
            items[n - 3] = .{ .br_if = b_d - 1 };
            out.items.len = n - 2;
        }
        return true;
    }

    // 3-inst rules:
    if (n >= 3) {
        const a = items[n - 3];
        const b = items[n - 2];
        const c = items[n - 1];

        // Z3 W31: `if void { br A } end` -> `drop` (A == 0) or `br_if (A - 1)` (A >= 1)
        if (a == .if_then and a.if_then == .void and b == .br and c == .end) {
            items[n - 3] = if (b.br == 0) .drop else .{ .br_if = b.br - 1 };
            out.items.len = n - 2;
            return true;
        }

        // Pure unop into `drop`: leaf; pure_unop; drop -> nop
        if (c == .drop and b == .simple and a.isPureZeroPopPush() and isPureNonTrappingUnop(b.simple)) {
            out.items.len = n - 3;
            return true;
        }

        // Z3 W2: <bool_cmp>; i32.const M; i32.and -> <bool_cmp> (when M & 1 == 1)
        if (a.isI32BoolCmp() and c == .simple) {
            if (isPlainI32Const(b)) |k| {
                if (c.simple == Op.i32_and and (k & 1) == 1) {
                    out.items.len = n - 2;
                    return true;
                }
                if (c.simple == Op.i32_eq and k == 1) {
                    out.items.len = n - 2;
                    return true;
                }
                if (c.simple == Op.i32_ne and k == 0) {
                    out.items.len = n - 2;
                    return true;
                }
                if (c.simple == Op.i32_eq and k == 0) {
                    items[n - 2] = .{ .simple = Op.i32_eqz };
                    out.items.len = n - 1;
                    return true;
                }
                if (c.simple == Op.i32_ne and k == 1) {
                    items[n - 2] = .{ .simple = Op.i32_eqz };
                    out.items.len = n - 1;
                    return true;
                }
            }
        }

        // Double negation into boolean branch consumer: i32.eqz; i32.eqz; (if|br_if) -> (if|br_if)
        if (a == .simple and a.simple == Op.i32_eqz and b == .simple and b.simple == Op.i32_eqz and
            (c == .if_then or c == .br_if))
        {
            items[n - 3] = c;
            out.items.len = n - 2;
            return true;
        }

        // Pure i32 constant folding (Z3 W5)
        if (isPlainI32Const(a)) |va| {
            if (isPlainI32Const(b)) |vb| {
                if (c == .simple) {
                    if (foldI32Binop(va, vb, c.simple)) |folded| {
                        items[n - 3] = .{ .i32_const = .{ .value = folded } };
                        out.items.len = n - 2;
                        return true;
                    }
                }
            }
        }

        // Pure i64 constant folding (Z3 W5)
        if (a == .i64_const and b == .i64_const and c == .simple) {
            if (foldI64Binop(a.i64_const, b.i64_const, c.simple)) |folded| {
                items[n - 3] = folded;
                out.items.len = n - 2;
                return true;
            }
        }
    }

    // 2-inst rules:
    if (n >= 2) {
        const prev = items[n - 2];
        const last = items[n - 1];

        // local.set x; local.get x -> nop (if single use or dead immediately after) or local.tee x
        if (prev == .local_set and last == .local_get and prev.local_set == last.local_get) {
            const loc = prev.local_set;
            if (read_counts[loc] == 1 or isLocalDeadAfter(rest, loc)) {
                out.items.len = n - 2;
                return true;
            } else {
                items[n - 2] = .{ .local_tee = loc };
                out.items.len = n - 1;
                return true;
            }
        }

        // local.get x; local.set x -> nop
        if (prev == .local_get and last == .local_set and prev.local_get == last.local_set) {
            out.items.len = n - 2;
            return true;
        }

        // local.get x; local.tee x -> local.get x
        if (prev == .local_get and last == .local_tee and prev.local_get == last.local_tee) {
            out.items.len = n - 1;
            return true;
        }

        // local.tee x; drop -> local.set x
        if (prev == .local_tee and last == .drop) {
            items[n - 2] = .{ .local_set = prev.local_tee };
            out.items.len = n - 1;
            return true;
        }

        // pure leaf; drop -> nop
        if (prev.isPureZeroPopPush() and last == .drop) {
            out.items.len = n - 2;
            return true;
        }

        // Z3 W2: <int_cmp>; i32.eqz -> <inverted_int_cmp>
        if (prev == .simple and last == .simple and last.simple == Op.i32_eqz) {
            if (Inst.invertIntCmpOpcode(prev.simple)) |inv| {
                items[n - 2] = .{ .simple = inv };
                out.items.len = n - 1;
                return true;
            }
        }

        // Constant unary folds (i32.eqz, i64.eqz, i64.extend_i32_u/s, i32.wrap_i64)
        // and dead constant-false conditional branch (`i32.const 0; br_if k -> nop`).
        if (isPlainI32Const(prev)) |v| {
            if (v == 0 and last == .br_if) {
                out.items.len = n - 2;
                return true;
            }
            if (last == .simple) {
                const sop = last.simple;
                if (sop == Op.i32_eqz) {
                    items[n - 2] = .{ .i32_const = .{ .value = if (v == 0) 1 else 0 } };
                    out.items.len = n - 1;
                    return true;
                } else if (sop == Op.i64_extend_i32_s) {
                    items[n - 2] = .{ .i64_const = @as(i64, v) };
                    out.items.len = n - 1;
                    return true;
                } else if (sop == Op.i64_extend_i32_u) {
                    items[n - 2] = .{ .i64_const = @intCast(@as(u32, @bitCast(v))) };
                    out.items.len = n - 1;
                    return true;
                } else if (sop == Op.i32_add or sop == Op.i32_sub or sop == Op.i32_or or sop == Op.i32_xor or
                    sop == Op.i32_shl or sop == Op.i32_shr_u or sop == Op.i32_shr_s or sop == Op.i32_rotl or sop == Op.i32_rotr)
                {
                    if (v == 0) {
                        out.items.len = n - 2;
                        return true;
                    }
                } else if (sop == Op.i32_eq) {
                    if (v == 0) {
                        items[n - 2] = .{ .simple = Op.i32_eqz };
                        out.items.len = n - 1;
                        return true;
                    }
                } else if (sop == Op.i32_mul) {
                    if (v == 1) {
                        out.items.len = n - 2;
                        return true;
                    }
                    const u: u32 = @bitCast(v);
                    if (u > 1 and isPowerOfTwoU32(u)) {
                        items[n - 2] = .{ .i32_const = .{ .value = @intCast(@ctz(u)) } };
                        items[n - 1] = .{ .simple = Op.i32_shl };
                        return true;
                    }
                } else if (sop == Op.i32_div_u) {
                    const u: u32 = @bitCast(v);
                    if (u == 1) {
                        out.items.len = n - 2;
                        return true;
                    }
                    if (u > 1 and isPowerOfTwoU32(u)) {
                        items[n - 2] = .{ .i32_const = .{ .value = @intCast(@ctz(u)) } };
                        items[n - 1] = .{ .simple = Op.i32_shr_u };
                        return true;
                    }
                } else if (sop == Op.i32_rem_u) {
                    const u: u32 = @bitCast(v);
                    if (u > 1 and isPowerOfTwoU32(u)) {
                        items[n - 2] = .{ .i32_const = .{ .value = @bitCast(u - 1) } };
                        items[n - 1] = .{ .simple = Op.i32_and };
                        return true;
                    }
                }
            }
        }

        if (prev == .i64_const and last == .simple) {
            const v = prev.i64_const;
            const sop = last.simple;
            if (sop == Op.i64_eqz) {
                items[n - 2] = .{ .i32_const = .{ .value = if (v == 0) 1 else 0 } };
                out.items.len = n - 1;
                return true;
            } else if (sop == Op.i32_wrap_i64) {
                const low: u32 = @truncate(@as(u64, @bitCast(v)));
                items[n - 2] = .{ .i32_const = .{ .value = @bitCast(low) } };
                out.items.len = n - 1;
                return true;
            } else if (sop == Op.i64_add or sop == Op.i64_sub or sop == Op.i64_or or sop == Op.i64_xor or
                sop == Op.i64_shl or sop == Op.i64_shr_u or sop == Op.i64_shr_s or sop == Op.i64_rotl or sop == Op.i64_rotr)
            {
                if (v == 0) {
                    out.items.len = n - 2;
                    return true;
                }
            } else if (sop == Op.i64_eq) {
                if (v == 0) {
                    items[n - 2] = .{ .simple = Op.i64_eqz };
                    out.items.len = n - 1;
                    return true;
                }
            } else if (sop == Op.i64_mul) {
                if (v == 1) {
                    out.items.len = n - 2;
                    return true;
                }
                const u: u64 = @bitCast(v);
                if (u > 1 and isPowerOfTwoU64(u)) {
                    items[n - 2] = .{ .i64_const = @intCast(@ctz(u)) };
                    items[n - 1] = .{ .simple = Op.i64_shl };
                    return true;
                }
            } else if (sop == Op.i64_div_u) {
                const u: u64 = @bitCast(v);
                if (u == 1) {
                    out.items.len = n - 2;
                    return true;
                }
                if (u > 1 and isPowerOfTwoU64(u)) {
                    items[n - 2] = .{ .i64_const = @intCast(@ctz(u)) };
                    items[n - 1] = .{ .simple = Op.i64_shr_u };
                    return true;
                }
            } else if (sop == Op.i64_rem_u) {
                const u: u64 = @bitCast(v);
                if (u > 1 and isPowerOfTwoU64(u)) {
                    items[n - 2] = .{ .i64_const = @bitCast(u - 1) };
                    items[n - 1] = .{ .simple = Op.i64_and };
                    return true;
                }
            }
        }
    }

    return false;
}

fn isSelectResultBool(prefix: []const Inst, is_bool: []const bool) bool {
    return matchBoolSelectLen(prefix, is_bool) != null;
}

fn matchBoolSelectLen(prefix: []const Inst, is_bool: []const bool) ?usize {
    // Match `<v1> <v2> <cond> select` where both `<v1>` and `<v2>` are 0/1-valued
    // expressions (`i32.const 0/1`, `is_bool` local, or nested bool `select`).
    if (prefix.len < 4 or prefix[prefix.len - 1] != .select) return null;
    var p = prefix.len - 1;
    // Skip `<cond>` (1-inst leaf, 2-inst `eqz`, or 3-inst binary compare).
    if (p == 0) return null;
    if (prefix[p - 1] == .local_get or isPlainI32Const(prefix[p - 1]) != null) {
        p -= 1;
    } else if (p >= 2 and prefix[p - 1].isI32BoolCmp()) {
        if (prefix[p - 1].simple == Op.i32_eqz or prefix[p - 1].simple == Op.i64_eqz) {
            if (prefix[p - 2] != .local_get) return null;
            p -= 2;
        } else {
            if (p < 3 or !prefix[p - 2].isPureZeroPopPush() or !prefix[p - 3].isPureZeroPopPush()) return null;
            p -= 3;
        }
    } else {
        return null;
    }
    // Check `<v2>` and `<v1>` are both 0/1-valued.
    for (0..2) |_| {
        if (p == 0) return null;
        const v = prefix[p - 1];
        if (v == .local_get and is_bool[v.local_get]) {
            p -= 1;
        } else if (isPlainI32Const(v)) |c| {
            if (c != 0 and c != 1) return null;
            p -= 1;
        } else if (v == .select) {
            const sub_len = matchBoolSelectLen(prefix[0..p], is_bool) orelse return null;
            p -= sub_len;
        } else {
            return null;
        }
    }
    return prefix.len - p;
}

/// Match a 1-to-3-instruction expression pushing 1 value without popping anything
/// from below it (`leaf`, `leaf; mem_load`, `leaf; pure_unop`, `leaf; leaf; pure_binop`).
fn matchSinglePushValLen(prefix: []const Inst) ?usize {
    const m = prefix.len;
    if (m == 0) return null;
    if (prefix[m - 1].isPureZeroPopPush()) return 1;
    if (m >= 2 and prefix[m - 1] == .mem_load and prefix[m - 2].isPureZeroPopPush()) return 2;
    if (m >= 2 and prefix[m - 1] == .simple and isPureNonTrappingUnop(prefix[m - 1].simple) and prefix[m - 2].isPureZeroPopPush()) return 2;
    if (m >= 3 and prefix[m - 1] == .simple and isPureNonTrappingBinop(prefix[m - 1].simple) and
        prefix[m - 2].isPureZeroPopPush() and prefix[m - 3].isPureZeroPopPush())
    {
        return 3;
    }
    return null;
}

/// Remove trivial `.block(.void)` wrappers:
/// - Case A: zero branches (`br`/`br_if`/`br_table`) target the block.
/// - Case B: straight-line body whose only branch is a single trailing `br 0`
///   right before `end` (optionally followed by `unreachable`).
/// Adjusts all inner `br`/`br_if`/`br_table` depths that cross unwrapped blocks.
fn elimTrivialBlocks(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const insts = func.insts.items;
    if (insts.len < 3) return false;

    const match_end = try allocator.alloc(u32, insts.len);
    defer allocator.free(match_end);
    @memset(match_end, std.math.maxInt(u32));

    var open_stack: std.ArrayList(u32) = .empty;
    defer open_stack.deinit(allocator);

    for (insts, 0..) |inst, pc| {
        switch (inst) {
            .block, .loop, .if_then => try open_stack.append(allocator, @intCast(pc)),
            .end => {
                if (open_stack.items.len > 0) {
                    const open_pc = open_stack.pop().?;
                    match_end[open_pc] = @intCast(pc);
                }
            },
            .nop,
            .else_branch,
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

    const delete_pc = try allocator.alloc(bool, insts.len);
    defer allocator.free(delete_pc);
    @memset(delete_pc, false);

    const unwrap_block = try allocator.alloc(bool, insts.len);
    defer allocator.free(unwrap_block);
    @memset(unwrap_block, false);

    var any_unwrap = false;
    for (insts, 0..) |inst, b_pc| {
        if (inst != .block or inst.block != .void) continue;
        const b_end = match_end[b_pc];
        if (b_end == std.math.maxInt(u32)) continue;

        var targeted_early = false;
        var trailing_br_pc: ?usize = null;
        var d: u32 = 0;

        var pc = b_pc + 1;
        while (pc < b_end) : (pc += 1) {
            switch (insts[pc]) {
                .block, .loop, .if_then => {
                    d += 1;
                },
                .end => {
                    if (d == 0) {
                        targeted_early = true;
                        break;
                    }
                    d -= 1;
                },
                .br => |k| {
                    if (k == d) {
                        if (d == 0) {
                            // Any flat instructions after `br 0` at depth 0 before `b_end`
                            // are unreachable dead tail (e.g. `unreachable` left after
                            // `foldDiamondsToSelect`); allow unwrapping if that tail has
                            // no structured control-flow tokens.
                            var tail_flat = true;
                            for (insts[pc + 1 .. b_end]) |tail_inst| {
                                switch (tail_inst) {
                                    .block, .loop, .if_then, .else_branch, .end => {
                                        tail_flat = false;
                                        break;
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
                            if (tail_flat) {
                                trailing_br_pc = pc;
                                break;
                            }
                        }
                        targeted_early = true;
                        break;
                    }
                },
                .br_if => |k| {
                    if (k == d) {
                        targeted_early = true;
                        break;
                    }
                },
                .br_table => |span| {
                    const targets = func.br_table_targets.items[span.start .. span.start + span.target_count + 1];
                    for (targets) |t| {
                        if (t == d) {
                            targeted_early = true;
                            break;
                        }
                    }
                    if (targeted_early) break;
                },
                .ret,
                .unreachable_op,
                .nop,
                .else_branch,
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
        if (targeted_early) continue;

        unwrap_block[b_pc] = true;
        delete_pc[b_pc] = true;
        delete_pc[b_end] = true;
        if (trailing_br_pc) |tpc| {
            for (tpc..b_end) |dpc| delete_pc[dpc] = true;
        }
        any_unwrap = true;
    }

    // Also delete dead single-arm `i32.const 0; if void { ... } end` (no `else` branch),
    // e.g. overflow traps proved impossible by Z3 W29 (`((x << 1) + 1) <u (x << 1) -> 0`).
    var pc_scan: usize = 1;
    while (pc_scan < insts.len) : (pc_scan += 1) {
        if (delete_pc[pc_scan]) continue;
        if (insts[pc_scan] == .if_then and insts[pc_scan].if_then == .void) {
            if (isPlainI32Const(insts[pc_scan - 1])) |v| {
                if (v == 0 and !delete_pc[pc_scan - 1]) {
                    const if_end = match_end[pc_scan];
                    if (if_end != std.math.maxInt(u32)) {
                        var has_else = false;
                        var depth: u32 = 0;
                        for (insts[pc_scan + 1 .. if_end]) |sub| {
                            switch (sub) {
                                .block, .loop, .if_then => depth += 1,
                                .end => {
                                    if (depth > 0) depth -= 1;
                                },
                                .else_branch => {
                                    if (depth == 0) {
                                        has_else = true;
                                        break;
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
                        if (!has_else) {
                            for (pc_scan - 1..if_end + 1) |dpc| delete_pc[dpc] = true;
                            any_unwrap = true;
                            pc_scan = if_end;
                        }
                    }
                }
            }
        }
    }

    if (!any_unwrap) return false;

    // Rewrite in one pass, tracking which enclosing frames were unwrapped so every
    // `br`/`br_if`/`br_table` depth crossing unwrapped blocks is decremented accurately.
    var frame_unwrapped: std.ArrayList(bool) = .empty;
    defer frame_unwrapped.deinit(allocator);

    const adjustDepth = struct {
        fn calc(stack: []const bool, depth: u32) u32 {
            var delta: u32 = 0;
            var rem: u32 = depth;
            var idx: usize = stack.len;
            while (rem > 0 and idx > 0) : (rem -= 1) {
                idx -= 1;
                if (stack[idx]) delta += 1;
            }
            return depth - delta;
        }
    }.calc;

    var write_idx: usize = 0;
    for (insts, 0..) |inst, pc| {
        const is_del = delete_pc[pc];
        switch (inst) {
            .block => try frame_unwrapped.append(allocator, unwrap_block[pc]),
            .loop, .if_then => try frame_unwrapped.append(allocator, false),
            .end => {
                if (frame_unwrapped.items.len > 0) _ = frame_unwrapped.pop();
            },
            .br => |k| {
                if (!is_del) {
                    insts[write_idx] = .{ .br = adjustDepth(frame_unwrapped.items, k) };
                    write_idx += 1;
                }
                continue;
            },
            .br_if => |k| {
                if (!is_del) {
                    insts[write_idx] = .{ .br_if = adjustDepth(frame_unwrapped.items, k) };
                    write_idx += 1;
                }
                continue;
            },
            .br_table => |span| {
                if (!is_del) {
                    const targets = func.br_table_targets.items[span.start .. span.start + span.target_count + 1];
                    for (targets) |*t| {
                        t.* = adjustDepth(frame_unwrapped.items, t.*);
                    }
                    insts[write_idx] = inst;
                    write_idx += 1;
                }
                continue;
            },
            .nop,
            .else_branch,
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
        if (!is_del) {
            insts[write_idx] = inst;
            write_idx += 1;
        }
    }
    func.insts.items.len = write_idx;
    return true;
}

fn isPureNonTrappingBinop(op: u8) bool {
    const table = comptime blk: {
        var t: [256]bool = @splat(false);
        for ([_]u8{
            Op.i32_add, Op.i32_sub, Op.i32_mul, Op.i32_and, Op.i32_or, Op.i32_xor, Op.i32_shl, Op.i32_shr_u, Op.i32_shr_s, Op.i32_rotl, Op.i32_rotr, Op.i32_eq, Op.i32_ne, Op.i32_lt_s, Op.i32_lt_u, Op.i32_gt_s, Op.i32_gt_u, Op.i32_le_s, Op.i32_le_u, Op.i32_ge_s, Op.i32_ge_u,
            Op.i64_add, Op.i64_sub, Op.i64_mul, Op.i64_and, Op.i64_or, Op.i64_xor, Op.i64_shl, Op.i64_shr_u, Op.i64_shr_s, Op.i64_rotl, Op.i64_rotr, Op.i64_eq, Op.i64_ne, Op.i64_lt_s, Op.i64_lt_u, Op.i64_gt_s, Op.i64_gt_u, Op.i64_le_s, Op.i64_le_u, Op.i64_ge_s, Op.i64_ge_u,
        }) |k| t[k] = true;
        break :blk t;
    };
    return table[op];
}

fn isPureNonTrappingUnop(op: u8) bool {
    const table = comptime blk: {
        var t: [256]bool = @splat(false);
        for ([_]u8{
            Op.i32_eqz, Op.i64_eqz, Op.i32_clz, Op.i32_ctz, Op.i32_popcnt, Op.i64_clz, Op.i64_ctz, Op.i64_popcnt, Op.i32_wrap_i64, Op.i64_extend_i32_s, Op.i64_extend_i32_u, Op.i32_extend8_s, Op.i32_extend16_s, Op.i64_extend8_s, Op.i64_extend16_s, Op.i64_extend32_s, Op.i32_reinterpret_f32, Op.i64_reinterpret_f64, Op.f32_reinterpret_i32, Op.f64_reinterpret_i64,
        }) |k| t[k] = true;
        break :blk t;
    };
    return table[op];
}

fn foldI32Binop(a: i32, b: i32, op: u8) ?i32 {
    const ua: u32 = @bitCast(a);
    const ub: u32 = @bitCast(b);
    if (op == Op.i32_add) return a +% b;
    if (op == Op.i32_sub) return a -% b;
    if (op == Op.i32_mul) return a *% b;
    if (op == Op.i32_and) return a & b;
    if (op == Op.i32_or) return a | b;
    if (op == Op.i32_xor) return a ^ b;
    if (op == Op.i32_shl) return @bitCast(ua << @truncate(ub));
    if (op == Op.i32_shr_u) return @bitCast(ua >> @truncate(ub));
    if (op == Op.i32_shr_s) return a >> @truncate(ub);
    if (op == Op.i32_eq) return if (a == b) 1 else 0;
    if (op == Op.i32_ne) return if (a != b) 1 else 0;
    if (op == Op.i32_lt_s) return if (a < b) 1 else 0;
    if (op == Op.i32_lt_u) return if (ua < ub) 1 else 0;
    if (op == Op.i32_gt_s) return if (a > b) 1 else 0;
    if (op == Op.i32_gt_u) return if (ua > ub) 1 else 0;
    if (op == Op.i32_le_s) return if (a <= b) 1 else 0;
    if (op == Op.i32_le_u) return if (ua <= ub) 1 else 0;
    if (op == Op.i32_ge_s) return if (a >= b) 1 else 0;
    if (op == Op.i32_ge_u) return if (ua >= ub) 1 else 0;
    return null;
}

fn foldI64Binop(a: i64, b: i64, op: u8) ?Inst {
    const ua: u64 = @bitCast(a);
    const ub: u64 = @bitCast(b);
    if (op == Op.i64_add) return .{ .i64_const = a +% b };
    if (op == Op.i64_sub) return .{ .i64_const = a -% b };
    if (op == Op.i64_mul) return .{ .i64_const = a *% b };
    if (op == Op.i64_and) return .{ .i64_const = a & b };
    if (op == Op.i64_or) return .{ .i64_const = a | b };
    if (op == Op.i64_xor) return .{ .i64_const = a ^ b };
    if (op == Op.i64_shl) return .{ .i64_const = @bitCast(ua << @truncate(ub)) };
    if (op == Op.i64_shr_u) return .{ .i64_const = @bitCast(ua >> @truncate(ub)) };
    if (op == Op.i64_shr_s) return .{ .i64_const = a >> @truncate(ub) };
    if (op == Op.i64_eq) return .{ .i32_const = .{ .value = if (a == b) 1 else 0 } };
    if (op == Op.i64_ne) return .{ .i32_const = .{ .value = if (a != b) 1 else 0 } };
    if (op == Op.i64_lt_s) return .{ .i32_const = .{ .value = if (a < b) 1 else 0 } };
    if (op == Op.i64_lt_u) return .{ .i32_const = .{ .value = if (ua < ub) 1 else 0 } };
    if (op == Op.i64_gt_s) return .{ .i32_const = .{ .value = if (a > b) 1 else 0 } };
    if (op == Op.i64_gt_u) return .{ .i32_const = .{ .value = if (ua > ub) 1 else 0 } };
    if (op == Op.i64_le_s) return .{ .i32_const = .{ .value = if (a <= b) 1 else 0 } };
    if (op == Op.i64_le_u) return .{ .i32_const = .{ .value = if (ua <= ub) 1 else 0 } };
    if (op == Op.i64_ge_s) return .{ .i32_const = .{ .value = if (a >= b) 1 else 0 } };
    if (op == Op.i64_ge_u) return .{ .i32_const = .{ .value = if (ua >= ub) 1 else 0 } };
    return null;
}

const PureAssign = struct {
    expr: []const Inst,
    dst: u32,
};

const max_diamond_assigns = 4;
const max_diamond_expr_insts = 8;

/// Returns `true` iff `expr` is a non-empty, pure, non-trapping, 0-pop, 1-push
/// expression (leaves, pure integer/reinterpret unops & binops, and `select`).
fn isPureSinglePushExpr(expr: []const Inst) bool {
    if (expr.len == 0 or expr.len > max_diamond_expr_insts) return false;
    var h: usize = 0;
    for (expr) |inst| {
        if (inst.isPureZeroPopPush()) {
            h += 1;
        } else if (inst == .simple and isPureNonTrappingUnop(inst.simple)) {
            if (h < 1) return false;
        } else if (inst == .simple and isPureNonTrappingBinop(inst.simple)) {
            if (h < 2) return false;
            h -= 1;
        } else if (inst == .select) {
            if (h < 3) return false;
            h -= 2;
        } else {
            return false;
        }
    }
    return h == 1;
}

fn exprReadsLocal(expr: []const Inst, loc: u32) bool {
    for (expr) |inst| {
        if (inst == .local_get and inst.local_get == loc) return true;
    }
    return false;
}

/// Parse `1..max_diamond_assigns` consecutive `(pure_single_push_expr; local.set dst)`
/// statements from `arm`. Returns the number of parsed assignments, or `0` if invalid.
fn parsePureAssignArm(arm: []const Inst, out_buf: *[max_diamond_assigns]PureAssign) usize {
    var count: usize = 0;
    var pos: usize = 0;
    while (pos < arm.len) {
        if (count >= max_diamond_assigns) return 0;
        var set_idx: usize = pos;
        while (set_idx < arm.len and arm[set_idx] != .local_set) : (set_idx += 1) {}
        if (set_idx >= arm.len) return 0;
        const expr = arm[pos..set_idx];
        if (!isPureSinglePushExpr(expr)) return 0;
        out_buf[count] = .{ .expr = expr, .dst = arm[set_idx].local_set };
        count += 1;
        pos = set_idx + 1;
    }
    return count;
}

const ParsedDiamond = struct {
    assigns_t: [max_diamond_assigns]PureAssign,
    assigns_f: [max_diamond_assigns]PureAssign,
    count: usize,
    branch_depth: ?u32,
    consumed: usize,
};

/// Try to parse a pure `if (void) ... else ... end` diamond starting at `slice[0]`,
/// either plain (no trailing `br`) or with matching `br D` in both arms followed by
/// `end; unreachable` (Z3 W8 + W16).
fn parseIfDiamond(slice: []const Inst) ?ParsedDiamond {
    if (slice.len < 7 or slice[0] != .if_then or slice[0].if_then != .void) return null;

    // Locate matching `else_branch` and `end` (no nested control blocks allowed).
    var else_pos: ?usize = null;
    var end_pos: ?usize = null;
    const scan_limit = @min(slice.len, 1 + 2 * (max_diamond_assigns * (max_diamond_expr_insts + 1) + 2) + 2);
    for (1..scan_limit) |k| {
        switch (slice[k]) {
            .block, .loop, .if_then => return null,
            .else_branch => {
                if (else_pos != null) return null;
                else_pos = k;
            },
            .end => {
                end_pos = k;
                break;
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
    const ep = else_pos orelse return null;
    const endp = end_pos orelse return null;
    var arm_t = slice[1..ep];
    var arm_f = slice[ep + 1 .. endp];
    if (arm_t.len == 0 or arm_f.len == 0) return null;

    var br_depth: ?u32 = null;
    var consumed: usize = endp + 1;
    if (arm_t[arm_t.len - 1] == .br and arm_f[arm_f.len - 1] == .br) {
        const dt = arm_t[arm_t.len - 1].br;
        const df = arm_f[arm_f.len - 1].br;
        if (dt != df or dt == 0) return null;
        br_depth = dt;
        arm_t = arm_t[0 .. arm_t.len - 1];
        arm_f = arm_f[0 .. arm_f.len - 1];
        // Trailing `unreachable` after `end` is optional: `WasmCodeGen` emits `end`
        // directly when both arms branch, while tests or other passes may emit `unreachable`.
        if (endp + 1 < slice.len and slice[endp + 1] == .unreachable_op) {
            consumed = endp + 2;
        }
    }

    var res: ParsedDiamond = .{
        .assigns_t = undefined,
        .assigns_f = undefined,
        .count = 0,
        .branch_depth = br_depth,
        .consumed = consumed,
    };
    const ct = parsePureAssignArm(arm_t, &res.assigns_t);
    const cf = parsePureAssignArm(arm_f, &res.assigns_f);
    if (ct == 0 or ct != cf) return null;
    for (0..ct) |m| {
        if (res.assigns_t[m].dst != res.assigns_f[m].dst) return null;
    }
    res.count = ct;
    return res;
}

fn canEmitMultiSelect(cond: []const Inst, assigns_t: []const PureAssign, assigns_f: []const PureAssign) bool {
    if (assigns_t.len == 1) return true;
    // For 2..4 assignments, require a single `local.get $c` condition so we never
    // re-evaluate comparisons or clobber `$c` before the final select.
    if (cond.len != 1 or cond[0] != .local_get) return false;
    const cond_loc = cond[0].local_get;
    for (0..assigns_t.len) |m| {
        const dst = assigns_t[m].dst;
        if (m + 1 < assigns_t.len and dst == cond_loc) return false;
        for (m + 1..assigns_t.len) |later| {
            if (exprReadsLocal(assigns_t[later].expr, dst) or exprReadsLocal(assigns_f[later].expr, dst)) {
                return false;
            }
        }
    }
    return true;
}

const IndexedLoadArm = struct {
    idx_loc: u32,
    tmp_loc: ?u32,
    shift: ?i32,
    base_loc: u32,
    load: WasmIR.MemOp,
    dst: u32,
};

/// Compute for each local whether any basic block in `func` reads it before writing it.
/// Any local with `upward_exposed[loc] == false` is strictly block-local and therefore
/// guaranteed dead at every basic-block / structured-block exit.
fn computeUpwardExposedLocals(allocator: Allocator, func: *const WasmIR.Func) Allocator.Error![]bool {
    const n_locals = func.local_types.items.len;
    const upward_exposed = try allocator.alloc(bool, n_locals);
    @memset(upward_exposed, false);
    const written_in_block = try allocator.alloc(bool, n_locals);
    defer allocator.free(written_in_block);
    @memset(written_in_block, false);

    for (func.insts.items) |inst| {
        if (isControlBoundary(inst)) {
            @memset(written_in_block, false);
            continue;
        }
        switch (inst) {
            .local_get => |loc| {
                if (loc < n_locals and !written_in_block[loc]) {
                    upward_exposed[loc] = true;
                }
            },
            .local_set => |loc| {
                if (loc < n_locals) written_in_block[loc] = true;
            },
            .local_tee => |loc| {
                if (loc < n_locals) written_in_block[loc] = true;
            },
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
    return upward_exposed;
}

/// Z3 W27a: Within a straight-line basic block with no intervening memory writes,
/// fold `v3 = i64.load(base + (wrap(select(idx1, idx2, pick)) << 3))` into
/// `v3 = select(v1, v2, pick)` when `v1 = i64.load(base + (wrap(idx1) << 3))` and
/// `v2 = i64.load(base + (wrap(idx2) << 3))` are live in locals.
fn elimRedundantSelectLoads(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const insts = func.insts.items;
    if (insts.len < 20) return false;

    const upward_exposed = try computeUpwardExposedLocals(allocator, func);
    defer allocator.free(upward_exposed);

    const TrackedLoad = struct {
        dst: u32,
        idx: u32,
        base: u32,
        valid: bool = false,
    };
    var tracked: [4]TrackedLoad = @splat(.{ .dst = 0, .idx = 0, .base = 0 });
    var next_slot: usize = 0;

    var changed = false;
    var i: usize = 0;
    while (i < insts.len) {
        const inst = insts[i];
        if (isControlBoundary(inst) or inst == .mem_store or inst == .call or
            inst == .call_indirect or inst == .memory_grow or inst == .prefixed)
        {
            for (&tracked) |*t| t.valid = false;
            i += 1;
            continue;
        }

        // Check for redundant 3rd load in ALL operand orders:
        //   Form 2c (select -> set idx_tmp, then base-first load):
        //     `local.get idx1; local.get idx2; local.get pick; select; local.set idx_tmp; local.get base; local.get idx_tmp; i32.wrap_i64; [local.tee t;] i32.const 3; i32.shl; i32.add; i64.load 0; local.set dst`
        //   Order A (base first): `local.get base; local.get idx1; local.get idx2; local.get pick; select; i32.wrap_i64; [local.tee t;] i32.const 3; i32.shl; i32.add; i64.load 0; local.set dst`
        //   Order B (idx first):  `local.get idx1; local.get idx2; local.get pick; select; i32.wrap_i64; [local.set t; [local.get base;] local.get t; | local.tee t;] i32.const 3; i32.shl; [local.get base;] i32.add; i64.load 0; local.set dst`
        if (i + 13 <= insts.len and
            insts[i] == .local_get and insts[i + 1] == .local_get and
            insts[i + 2] == .local_get and insts[i + 3] == .select and
            insts[i + 4] == .local_set and
            insts[i + 5] == .local_get and
            insts[i + 6] == .local_get and insts[i + 6].local_get == insts[i + 4].local_set and
            insts[i + 7] == .simple and insts[i + 7].simple == Op.i32_wrap_i64)
        {
            const idx1 = insts[i].local_get;
            const idx2 = insts[i + 1].local_get;
            const pick = insts[i + 2].local_get;
            const idx_tmp = insts[i + 4].local_set;
            const base = insts[i + 5].local_get;
            var p = i + 8;
            var tmp_opt: ?u32 = null;
            if (p < insts.len and insts[p] == .local_tee) {
                tmp_opt = insts[p].local_tee;
                p += 1;
            }
            if (p + 5 <= insts.len and
                isPlainI32Const(insts[p]) == 3 and
                insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_shl and
                insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_add and
                insts[p + 3] == .mem_load and insts[p + 3].mem_load.opcode == Op.i64_load and
                insts[p + 3].mem_load.offset == 0 and
                insts[p + 4] == .local_set)
            {
                const end_i = p + 5;
                const idx_tmp_dead = (idx_tmp < upward_exposed.len and !upward_exposed[idx_tmp]) or isLocalDeadAfter(insts[end_i..], idx_tmp);
                const tmp_ok = if (tmp_opt) |tmp|
                    ((tmp < upward_exposed.len and !upward_exposed[tmp]) or isLocalDeadAfter(insts[end_i..], tmp))
                else
                    true;
                if (idx_tmp_dead and tmp_ok) {
                    const dst = insts[p + 4].local_set;
                    var v1_opt: ?u32 = null;
                    var v2_opt: ?u32 = null;
                    for (tracked) |t| {
                        if (!t.valid or t.base != base) continue;
                        if (t.idx == idx1) v1_opt = t.dst;
                        if (t.idx == idx2) v2_opt = t.dst;
                    }
                    if (v1_opt != null and v2_opt != null) {
                        insts[i] = .{ .local_get = v1_opt.? };
                        insts[i + 1] = .{ .local_get = v2_opt.? };
                        insts[i + 2] = .{ .local_get = pick };
                        insts[i + 3] = .select;
                        insts[i + 4] = .{ .local_set = dst };
                        for (i + 5..end_i) |k| insts[k] = .nop;
                        for (&tracked) |*t| {
                            if (t.valid and (t.dst == dst or t.idx == dst or t.base == dst)) t.valid = false;
                        }
                        changed = true;
                        i = end_i;
                        continue;
                    }
                }
            }
        }

        if (i + 11 <= insts.len and
            insts[i] == .local_get and insts[i + 1] == .local_get and
            insts[i + 2] == .local_get and insts[i + 3] == .local_get and
            insts[i + 4] == .select and
            insts[i + 5] == .simple and insts[i + 5].simple == Op.i32_wrap_i64)
        {
            const base = insts[i].local_get;
            const idx1 = insts[i + 1].local_get;
            const idx2 = insts[i + 2].local_get;
            const pick = insts[i + 3].local_get;
            var p = i + 6;
            var tmp_opt: ?u32 = null;
            if (p < insts.len and insts[p] == .local_tee) {
                tmp_opt = insts[p].local_tee;
                p += 1;
            }
            if (p + 5 <= insts.len and
                isPlainI32Const(insts[p]) == 3 and
                insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_shl and
                insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_add and
                insts[p + 3] == .mem_load and insts[p + 3].mem_load.opcode == Op.i64_load and
                insts[p + 3].mem_load.offset == 0 and
                insts[p + 4] == .local_set)
            {
                const end_i = p + 5;
                const tmp_ok = if (tmp_opt) |tmp|
                    ((tmp < upward_exposed.len and !upward_exposed[tmp]) or isLocalDeadAfter(insts[end_i..], tmp))
                else
                    true;
                if (tmp_ok) {
                    const dst = insts[p + 4].local_set;
                    var v1_opt: ?u32 = null;
                    var v2_opt: ?u32 = null;
                    for (tracked) |t| {
                        if (!t.valid or t.base != base) continue;
                        if (t.idx == idx1) v1_opt = t.dst;
                        if (t.idx == idx2) v2_opt = t.dst;
                    }
                    if (v1_opt != null and v2_opt != null) {
                        insts[i] = .{ .local_get = v1_opt.? };
                        insts[i + 1] = .{ .local_get = v2_opt.? };
                        insts[i + 2] = .{ .local_get = pick };
                        insts[i + 3] = .select;
                        insts[i + 4] = .{ .local_set = dst };
                        for (i + 5..end_i) |k| insts[k] = .nop;
                        for (&tracked) |*t| {
                            if (t.valid and (t.dst == dst or t.idx == dst or t.base == dst)) t.valid = false;
                        }
                        changed = true;
                        i = end_i;
                        continue;
                    }
                }
            }
        }

        if (i + 11 <= insts.len and
            insts[i] == .local_get and insts[i + 1] == .local_get and
            insts[i + 2] == .local_get and insts[i + 3] == .select and
            insts[i + 4] == .simple and insts[i + 4].simple == Op.i32_wrap_i64)
        {
            const idx1 = insts[i].local_get;
            const idx2 = insts[i + 1].local_get;
            const pick = insts[i + 2].local_get;
            var p = i + 5;
            var tmp_opt: ?u32 = null;
            var base_opt: ?u32 = null;
            if (p + 3 < insts.len and insts[p] == .local_set and insts[p + 1] == .local_get and
                insts[p + 2] == .local_get and insts[p].local_set == insts[p + 2].local_get)
            {
                // `local.set tmp; local.get base; local.get tmp`
                tmp_opt = insts[p].local_set;
                base_opt = insts[p + 1].local_get;
                p += 3;
            } else if (p + 2 < insts.len and insts[p] == .local_set and insts[p + 1] == .local_get and
                insts[p].local_set == insts[p + 1].local_get)
            {
                tmp_opt = insts[p].local_set;
                p += 2;
            } else if (p < insts.len and insts[p] == .local_tee) {
                tmp_opt = insts[p].local_tee;
                p += 1;
            }
            var end_i: usize = 0;
            var dst: u32 = 0;
            var matched = false;
            if (base_opt != null) {
                if (p + 5 <= insts.len and
                    isPlainI32Const(insts[p]) == 3 and
                    insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_shl and
                    insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_add and
                    insts[p + 3] == .mem_load and insts[p + 3].mem_load.opcode == Op.i64_load and
                    insts[p + 3].mem_load.offset == 0 and
                    insts[p + 4] == .local_set)
                {
                    dst = insts[p + 4].local_set;
                    end_i = p + 5;
                    matched = true;
                }
            } else if (p + 6 <= insts.len and
                isPlainI32Const(insts[p]) == 3 and
                insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_shl and
                insts[p + 2] == .local_get and
                insts[p + 3] == .simple and insts[p + 3].simple == Op.i32_add and
                insts[p + 4] == .mem_load and insts[p + 4].mem_load.opcode == Op.i64_load and
                insts[p + 4].mem_load.offset == 0 and
                insts[p + 5] == .local_set)
            {
                base_opt = insts[p + 2].local_get;
                dst = insts[p + 5].local_set;
                end_i = p + 6;
                matched = true;
            }
            if (matched) {
                const tmp_ok = if (tmp_opt) |tmp|
                    ((tmp < upward_exposed.len and !upward_exposed[tmp]) or isLocalDeadAfter(insts[end_i..], tmp))
                else
                    true;
                if (tmp_ok) {
                    const base = base_opt.?;
                    var v1_opt: ?u32 = null;
                    var v2_opt: ?u32 = null;
                    for (tracked) |t| {
                        if (!t.valid or t.base != base) continue;
                        if (t.idx == idx1) v1_opt = t.dst;
                        if (t.idx == idx2) v2_opt = t.dst;
                    }
                    if (v1_opt != null and v2_opt != null) {
                        insts[i] = .{ .local_get = v1_opt.? };
                        insts[i + 1] = .{ .local_get = v2_opt.? };
                        insts[i + 2] = .{ .local_get = pick };
                        insts[i + 3] = .select;
                        insts[i + 4] = .{ .local_set = dst };
                        for (i + 5..end_i) |k| insts[k] = .nop;
                        for (&tracked) |*t| {
                            if (t.valid and (t.dst == dst or t.idx == dst or t.base == dst)) t.valid = false;
                        }
                        changed = true;
                        i = end_i;
                        continue;
                    }
                }
            }
        }

        // Record indexed `i64.load` in BOTH operand orders:
        //   Order A: `local.get base; local.get idx; i32.wrap_i64; [local.tee t;] i32.const 3; i32.shl; i32.add; i64.load 0; local.set dst`
        //   Order B: `local.get idx; i32.wrap_i64; [local.set t; [local.get base;] local.get t; | local.tee t;] i32.const 3; i32.shl; [local.get base;] i32.add; i64.load 0; local.set dst`
        if (i + 8 <= insts.len and insts[i] == .local_get and insts[i + 1] == .local_get and
            insts[i + 2] == .simple and insts[i + 2].simple == Op.i32_wrap_i64)
        {
            const base_loc = insts[i].local_get;
            const idx_loc = insts[i + 1].local_get;
            var p = i + 3;
            var tmp_opt: ?u32 = null;
            if (p < insts.len and insts[p] == .local_tee) {
                tmp_opt = insts[p].local_tee;
                p += 1;
            }
            if (p + 5 <= insts.len and
                isPlainI32Const(insts[p]) == 3 and
                insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_shl and
                insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_add and
                insts[p + 3] == .mem_load and insts[p + 3].mem_load.opcode == Op.i64_load and
                insts[p + 3].mem_load.offset == 0 and
                insts[p + 4] == .local_set)
            {
                const dst_loc = insts[p + 4].local_set;
                if (tmp_opt) |tmp| {
                    for (&tracked) |*t| {
                        if (t.valid and (t.dst == tmp or t.idx == tmp or t.base == tmp)) t.valid = false;
                    }
                }
                for (&tracked) |*t| {
                    if (t.valid and (t.dst == dst_loc or t.idx == dst_loc or t.base == dst_loc)) t.valid = false;
                }
                if (dst_loc != idx_loc and dst_loc != base_loc) {
                    tracked[next_slot] = .{ .dst = dst_loc, .idx = idx_loc, .base = base_loc, .valid = true };
                    next_slot = (next_slot + 1) & 3;
                }
                i = p + 5;
                continue;
            }
        }

        if (i + 8 <= insts.len and insts[i] == .local_get and
            insts[i + 1] == .simple and insts[i + 1].simple == Op.i32_wrap_i64)
        {
            const idx_loc = insts[i].local_get;
            var p = i + 2;
            var tmp_opt: ?u32 = null;
            var base_opt: ?u32 = null;
            if (p + 3 < insts.len and insts[p] == .local_set and insts[p + 1] == .local_get and
                insts[p + 2] == .local_get and insts[p].local_set == insts[p + 2].local_get)
            {
                tmp_opt = insts[p].local_set;
                base_opt = insts[p + 1].local_get;
                p += 3;
            } else if (p + 2 < insts.len and insts[p] == .local_set and insts[p + 1] == .local_get and
                insts[p].local_set == insts[p + 1].local_get)
            {
                tmp_opt = insts[p].local_set;
                p += 2;
            } else if (p < insts.len and insts[p] == .local_tee) {
                tmp_opt = insts[p].local_tee;
                p += 1;
            }
            var dst_loc: u32 = 0;
            var end_i: usize = 0;
            var matched = false;
            if (base_opt != null) {
                if (p + 5 <= insts.len and
                    isPlainI32Const(insts[p]) == 3 and
                    insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_shl and
                    insts[p + 2] == .simple and insts[p + 2].simple == Op.i32_add and
                    insts[p + 3] == .mem_load and insts[p + 3].mem_load.opcode == Op.i64_load and
                    insts[p + 3].mem_load.offset == 0 and
                    insts[p + 4] == .local_set)
                {
                    dst_loc = insts[p + 4].local_set;
                    end_i = p + 5;
                    matched = true;
                }
            } else if (p + 6 <= insts.len and
                isPlainI32Const(insts[p]) == 3 and
                insts[p + 1] == .simple and insts[p + 1].simple == Op.i32_shl and
                insts[p + 2] == .local_get and
                insts[p + 3] == .simple and insts[p + 3].simple == Op.i32_add and
                insts[p + 4] == .mem_load and insts[p + 4].mem_load.opcode == Op.i64_load and
                insts[p + 4].mem_load.offset == 0 and
                insts[p + 5] == .local_set)
            {
                base_opt = insts[p + 2].local_get;
                dst_loc = insts[p + 5].local_set;
                end_i = p + 6;
                matched = true;
            }
            if (matched) {
                const base_loc = base_opt.?;
                if (tmp_opt) |tmp| {
                    for (&tracked) |*t| {
                        if (t.valid and (t.dst == tmp or t.idx == tmp or t.base == tmp)) t.valid = false;
                    }
                }
                for (&tracked) |*t| {
                    if (t.valid and (t.dst == dst_loc or t.idx == dst_loc or t.base == dst_loc)) t.valid = false;
                }
                if (dst_loc != idx_loc and dst_loc != base_loc) {
                    tracked[next_slot] = .{ .dst = dst_loc, .idx = idx_loc, .base = base_loc, .valid = true };
                    next_slot = (next_slot + 1) & 3;
                }
                i = end_i;
                continue;
            }
        }

        // Invalidate tracked entries on any local write.
        switch (inst) {
            .local_set => |loc| {
                for (&tracked) |*t| {
                    if (t.valid and (t.dst == loc or t.idx == loc or t.base == loc)) t.valid = false;
                }
            },
            .local_tee => |loc| {
                for (&tracked) |*t| {
                    if (t.valid and (t.dst == loc or t.idx == loc or t.base == loc)) t.valid = false;
                }
            },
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
        i += 1;
    }

    return changed;
}

fn parseIndexedLoadArm(arm: []const Inst, read_counts: []const u32, upward_exposed: []const bool, after_block: []const Inst) ?IndexedLoadArm {
    var p: usize = 0;
    var tmp_loc: ?u32 = null;
    var idx_loc: u32 = 0;
    var base_loc: u32 = 0;
    var shift: ?i32 = null;

    if (p + 3 < arm.len and arm[p] == .local_get and
        arm[p + 1] == .simple and arm[p + 1].simple == Op.i32_wrap_i64 and
        arm[p + 2] == .local_set)
    {
        const t = arm[p + 2].local_set;
        if (t >= read_counts.len or (read_counts[t] != 1 and upward_exposed[t] and !isLocalDeadAfter(after_block, t))) return null;
        idx_loc = arm[p].local_get;
        tmp_loc = t;
        p += 3;

        if (p + 5 < arm.len and arm[p] == .local_get and arm[p].local_get == t and
            isPlainI32Const(arm[p + 1]) != null and
            arm[p + 2] == .simple and arm[p + 2].simple == Op.i32_shl and
            arm[p + 3] == .local_get and
            arm[p + 4] == .simple and arm[p + 4].simple == Op.i32_add)
        {
            shift = isPlainI32Const(arm[p + 1]).?;
            base_loc = arm[p + 3].local_get;
            p += 5;
        } else if (p + 5 < arm.len and arm[p] == .local_get and
            arm[p + 1] == .local_get and arm[p + 1].local_get == t and
            isPlainI32Const(arm[p + 2]) != null and
            arm[p + 3] == .simple and arm[p + 3].simple == Op.i32_shl and
            arm[p + 4] == .simple and arm[p + 4].simple == Op.i32_add)
        {
            base_loc = arm[p].local_get;
            shift = isPlainI32Const(arm[p + 2]).?;
            p += 5;
        } else if (p + 3 < arm.len and arm[p] == .local_get and arm[p + 1] == .local_get and
            arm[p + 2] == .simple and arm[p + 2].simple == Op.i32_add)
        {
            if (arm[p].local_get == t) {
                base_loc = arm[p + 1].local_get;
            } else if (arm[p + 1].local_get == t) {
                base_loc = arm[p].local_get;
            } else {
                return null;
            }
            p += 3;
        } else {
            return null;
        }
    } else if (p + 6 < arm.len and arm[p] == .local_get and
        arm[p + 1] == .simple and arm[p + 1].simple == Op.i32_wrap_i64 and
        isPlainI32Const(arm[p + 2]) != null and
        arm[p + 3] == .simple and arm[p + 3].simple == Op.i32_shl and
        arm[p + 4] == .local_get and
        arm[p + 5] == .simple and arm[p + 5].simple == Op.i32_add)
    {
        idx_loc = arm[p].local_get;
        shift = isPlainI32Const(arm[p + 2]).?;
        base_loc = arm[p + 4].local_get;
        p += 6;
    } else if (p + 6 < arm.len and arm[p] == .local_get and
        arm[p + 1] == .local_get and
        arm[p + 2] == .simple and arm[p + 2].simple == Op.i32_wrap_i64 and
        isPlainI32Const(arm[p + 3]) != null and
        arm[p + 4] == .simple and arm[p + 4].simple == Op.i32_shl and
        arm[p + 5] == .simple and arm[p + 5].simple == Op.i32_add)
    {
        base_loc = arm[p].local_get;
        idx_loc = arm[p + 1].local_get;
        shift = isPlainI32Const(arm[p + 3]).?;
        p += 6;
    } else if (p + 4 < arm.len and arm[p] == .local_get and
        arm[p + 1] == .simple and arm[p + 1].simple == Op.i32_wrap_i64 and
        arm[p + 2] == .local_get and
        arm[p + 3] == .simple and arm[p + 3].simple == Op.i32_add)
    {
        idx_loc = arm[p].local_get;
        base_loc = arm[p + 2].local_get;
        p += 4;
    } else if (p + 4 < arm.len and arm[p] == .local_get and
        arm[p + 1] == .local_get and
        arm[p + 2] == .simple and arm[p + 2].simple == Op.i32_wrap_i64 and
        arm[p + 3] == .simple and arm[p + 3].simple == Op.i32_add)
    {
        base_loc = arm[p].local_get;
        idx_loc = arm[p + 1].local_get;
        p += 4;
    } else if (p + 7 < arm.len and arm[p] == .local_get and
        arm[p + 1] == .simple and arm[p + 1].simple == Op.i32_wrap_i64 and
        arm[p + 2] == .local_tee and
        isPlainI32Const(arm[p + 3]) != null and
        arm[p + 4] == .simple and arm[p + 4].simple == Op.i32_shl and
        arm[p + 5] == .local_get and
        arm[p + 6] == .simple and arm[p + 6].simple == Op.i32_add)
    {
        const t = arm[p + 2].local_tee;
        if (t >= read_counts.len or (read_counts[t] != 0 and upward_exposed[t] and !isLocalDeadAfter(after_block, t))) return null;
        idx_loc = arm[p].local_get;
        tmp_loc = t;
        shift = isPlainI32Const(arm[p + 3]).?;
        base_loc = arm[p + 5].local_get;
        p += 7;
    } else {
        return null;
    }

    if (p + 2 != arm.len) return null;
    if (arm[p] != .mem_load or arm[p + 1] != .local_set) return null;
    return .{
        .idx_loc = idx_loc,
        .tmp_loc = tmp_loc,
        .shift = shift,
        .base_loc = base_loc,
        .load = arm[p].mem_load,
        .dst = arm[p + 1].local_set,
    };
}

const ParsedLoadDiamond = struct {
    idx_loc: u32,
    shift: ?i32,
    base_t: u32,
    base_f: u32,
    load: WasmIR.MemOp,
    dst: u32,
    consumed: usize,
};

/// Match Z3 W26: `block void { <cond_1..3>; if void { tmp=wrap(i); dst=load(base_t + (tmp<<s)); br 1 } else { tmp=wrap(i); dst=load(base_f + (tmp<<s)); br 1 } [unreachable] }`.
fn parseIndexedLoadDiamondBlock(slice: []const Inst, cond_len: usize, read_counts: []const u32, upward_exposed: []const bool) ?ParsedLoadDiamond {
    const start = 1 + cond_len;
    if (start + 12 >= slice.len) return null;
    if (slice[start] != .if_then or slice[start].if_then != .void) return null;

    var depth: u32 = 0;
    var else_pos: ?usize = null;
    var end_pos: ?usize = null;
    var p: usize = start + 1;
    while (p < slice.len) : (p += 1) {
        switch (slice[p]) {
            .block, .loop, .if_then => depth += 1,
            .else_branch => if (depth == 0) {
                else_pos = p;
            },
            .end => {
                if (depth == 0) {
                    end_pos = p;
                    break;
                }
                depth -= 1;
            },
            .nop,
            .unreachable_op,
            .br,
            .br_if,
            .br_table,
            .ret,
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
    const ep = else_pos orelse return null;
    const endp = end_pos orelse return null;
    if (ep <= start + 2 or endp <= ep + 2) return null;
    if (slice[ep - 1] != .br or slice[ep - 1].br != 1) return null;
    if (slice[endp - 1] != .br or slice[endp - 1].br != 1) return null;

    var block_end = endp + 1;
    if (block_end < slice.len and (slice[block_end] == .unreachable_op or slice[block_end] == .br)) block_end += 1;
    if (block_end >= slice.len or slice[block_end] != .end) return null;

    const after_block = slice[block_end + 1 ..];
    const arm_t = parseIndexedLoadArm(slice[start + 1 .. ep - 1], read_counts, upward_exposed, after_block) orelse return null;
    const arm_f = parseIndexedLoadArm(slice[ep + 1 .. endp - 1], read_counts, upward_exposed, after_block) orelse return null;
    if (arm_t.idx_loc != arm_f.idx_loc or arm_t.shift != arm_f.shift or arm_t.dst != arm_f.dst) return null;
    if (arm_t.load.opcode != arm_f.load.opcode or arm_t.load.offset != arm_f.load.offset) return null;

    return .{
        .idx_loc = arm_t.idx_loc,
        .shift = arm_t.shift,
        .base_t = arm_t.base_loc,
        .base_f = arm_f.base_loc,
        .load = .{
            .opcode = arm_t.load.opcode,
            .align_log2 = @min(arm_t.load.align_log2, arm_f.load.align_log2),
            .offset = arm_t.load.offset,
        },
        .dst = arm_t.dst,
        .consumed = block_end + 1,
    };
}

/// Fold pure `if (c) { x = a } else { x = b }` diamonds—including zero-flag
/// join blocks `block { if (c) { ...; br 1 } else { ...; br 1 } unreachable }`,
/// nested `br D` diamonds, identical-opcode indexed load diamonds, and tail
/// block-exit diamonds (`br_if 0` or `if/else` with `br 1`)—into branchless
/// `select` (Z3 W8 + W16 + W26 + W31).
fn foldDiamondsToSelect(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const src = func.insts.items;
    if (src.len < 8) return false;

    const read_counts = try countLocalReads(allocator, func);
    defer allocator.free(read_counts);

    const upward_exposed = try computeUpwardExposedLocals(allocator, func);
    defer allocator.free(upward_exposed);

    var out: std.ArrayList(Inst) = .empty;
    defer out.deinit(allocator);
    try out.ensureTotalCapacity(allocator, src.len);

    const CtrlKind = enum { block, loop, if_then };
    var ctrl_stack: std.ArrayList(CtrlKind) = .empty;
    defer ctrl_stack.deinit(allocator);

    var changed = false;
    var i: usize = 0;
    while (i < src.len) {
        // Form A (Z3 W16 + W26): `block void; <cond_1..3>; if void { ...; br 1 } else { ...; br 1 } end; [unreachable|br;] end`
        if (src[i] == .block and src[i].block == .void) {
            var matched_block = false;
            for ([_]usize{ 1, 2, 3 }) |cond_len| {
                if (i + 1 + cond_len >= src.len) break;
                const cond_slice = src[i + 1 .. i + 1 + cond_len];
                if (matchPureCondTail(cond_slice) != cond_len) continue;
                if (parseIfDiamond(src[i + 1 + cond_len ..])) |dia| {
                    if (dia.branch_depth == 1 and
                        i + 1 + cond_len + dia.consumed < src.len and
                        src[i + 1 + cond_len + dia.consumed] == .end and
                        canEmitMultiSelect(cond_slice, dia.assigns_t[0..dia.count], dia.assigns_f[0..dia.count]))
                    {
                        for (0..dia.count) |m| {
                            try out.appendSlice(allocator, dia.assigns_t[m].expr);
                            try out.appendSlice(allocator, dia.assigns_f[m].expr);
                            try out.appendSlice(allocator, cond_slice);
                            try out.append(allocator, .select);
                            try out.append(allocator, .{ .local_set = dia.assigns_t[m].dst });
                        }
                        i += 1 + cond_len + dia.consumed + 1;
                        changed = true;
                        matched_block = true;
                        break;
                    }
                }
                if (parseIndexedLoadDiamondBlock(src[i..], cond_len, read_counts, upward_exposed)) |ld| {
                    // Z3 W26: `dst = load((wrap(idx) [<< shift]) + select(base_t, base_f, cond))`
                    try out.append(allocator, .{ .local_get = ld.idx_loc });
                    try out.append(allocator, .{ .simple = Op.i32_wrap_i64 });
                    if (ld.shift) |sh| {
                        try out.append(allocator, .{ .i32_const = .{ .value = sh } });
                        try out.append(allocator, .{ .simple = Op.i32_shl });
                    }
                    try out.append(allocator, .{ .local_get = ld.base_t });
                    try out.append(allocator, .{ .local_get = ld.base_f });
                    try out.appendSlice(allocator, cond_slice);
                    try out.append(allocator, .select);
                    try out.append(allocator, .{ .simple = Op.i32_add });
                    try out.append(allocator, .{ .mem_load = ld.load });
                    try out.append(allocator, .{ .local_set = ld.dst });
                    i += ld.consumed;
                    changed = true;
                    matched_block = true;
                    break;
                }
            }
            if (matched_block) continue;
        }

        // Form B (Z3 W8 + W16): plain `if ... else ... end` or nested `if ... br D; else ... br D; end; unreachable`
        if (parseIfDiamond(src[i..])) |dia| {
            const cond_len: usize = matchPureCondTail(out.items);
            if (cond_len > 0) {
                const start = out.items.len - cond_len;
                if (canEmitMultiSelect(out.items[start..], dia.assigns_t[0..dia.count], dia.assigns_f[0..dia.count])) {
                    var cond_buf: [3]Inst = undefined;
                    @memcpy(cond_buf[0..cond_len], out.items[start..]);
                    out.items.len = start;
                    for (0..dia.count) |m| {
                        try out.appendSlice(allocator, dia.assigns_t[m].expr);
                        try out.appendSlice(allocator, dia.assigns_f[m].expr);
                        try out.appendSlice(allocator, cond_buf[0..cond_len]);
                        try out.append(allocator, .select);
                        try out.append(allocator, .{ .local_set = dia.assigns_t[m].dst });
                    }
                    if (dia.branch_depth) |d| {
                        try out.append(allocator, .{ .br = d - 1 });
                    }
                    i += dia.consumed;
                    changed = true;
                    continue;
                }
            }
        }

        // Form C (Z3 W31): tail block-exit diamond inside a `block` into branchless `select`:
        //   1. `<cond>; br_if 0; val_a; local.set dst; br D; end; val_b; local.set dst; (br D-1 | end)`
        //   2. `<cond>; if void { val_a; local.set dst; br D+1 } else { br 1 } end; [unreachable;] end; val_b; local.set dst; (br D-1 | end)`
        //   3. `<cond>; if void { br 1 } else { val_a; local.set dst; br D+1 } end; [unreachable;] end; val_b; local.set dst; (br D-1 | end)`
        //   4. `<cond>; if void { br 1 } end; val_a; local.set dst; br D; end; val_b; local.set dst; (br D-1 | end)`
        if (ctrl_stack.items.len > 0 and ctrl_stack.items[ctrl_stack.items.len - 1] == .block) {
            if (src[i] == .br_if and src[i].br_if == 0 and
                i + 7 < src.len and
                src[i + 1].isPureZeroPopPush() and
                src[i + 2] == .local_set and
                src[i + 3] == .br and src[i + 3].br >= 1 and
                src[i + 4] == .end and
                src[i + 5].isPureZeroPopPush() and
                src[i + 6] == .local_set and src[i + 6].local_set == src[i + 2].local_set)
            {
                const br_d = src[i + 3].br;
                const after_ok = (src[i + 7] == .br and src[i + 7].br == br_d - 1) or
                    (br_d == 1 and src[i + 7] == .end);
                if (after_ok) {
                    const cond_len: usize = matchPureCondTail(out.items);
                    if (cond_len > 0) {
                        const start = out.items.len - cond_len;
                        var cond_buf: [3]Inst = undefined;
                        @memcpy(cond_buf[0..cond_len], out.items[start..]);
                        out.items.len = start;
                        try out.append(allocator, src[i + 5]);
                        try out.append(allocator, src[i + 1]);
                        try out.appendSlice(allocator, cond_buf[0..cond_len]);
                        try out.append(allocator, .select);
                        try out.append(allocator, .{ .local_set = src[i + 2].local_set });
                        try out.append(allocator, .{ .br = br_d });
                        i += 4;
                        changed = true;
                        continue;
                    }
                }
            }
            if (src[i] == .if_then and src[i].if_then == .void) {
                // Variant 4: `if void { br 1 } end; val_a; local.set dst; br D; end; val_b; local.set dst; (br D-1 | end)`
                if (i + 9 < src.len and
                    src[i + 1] == .br and src[i + 1].br == 1 and
                    src[i + 2] == .end and
                    src[i + 3].isPureZeroPopPush() and
                    src[i + 4] == .local_set and
                    src[i + 5] == .br and src[i + 5].br >= 1 and
                    src[i + 6] == .end and
                    src[i + 7].isPureZeroPopPush() and
                    src[i + 8] == .local_set and src[i + 8].local_set == src[i + 4].local_set)
                {
                    const br_d = src[i + 5].br;
                    const after_ok = (src[i + 9] == .br and src[i + 9].br == br_d - 1) or
                        (br_d == 1 and src[i + 9] == .end);
                    if (after_ok) {
                        const cond_len: usize = matchPureCondTail(out.items);
                        if (cond_len > 0) {
                            const start = out.items.len - cond_len;
                            var cond_buf: [3]Inst = undefined;
                            @memcpy(cond_buf[0..cond_len], out.items[start..]);
                            out.items.len = start;
                            try out.append(allocator, src[i + 7]);
                            try out.append(allocator, src[i + 3]);
                            try out.appendSlice(allocator, cond_buf[0..cond_len]);
                            try out.append(allocator, .select);
                            try out.append(allocator, .{ .local_set = src[i + 4].local_set });
                            try out.append(allocator, .{ .br = br_d });
                            i += 6;
                            changed = true;
                            continue;
                        }
                    }
                }
                // Variant 5 (single-arm `if` falling through to enclosing `block` end):
                //   `if void { val_a; local.set dst; br D_in } end; [br 0;] end; val_b; local.set dst; (br D_in-2 | end)`
                if (i + 4 < src.len and
                    src[i + 1].isPureZeroPopPush() and
                    src[i + 2] == .local_set and
                    src[i + 3] == .br and src[i + 3].br >= 2 and
                    src[i + 4] == .end)
                {
                    const after_if = if (i + 5 < src.len and src[i + 5] == .br and src[i + 5].br == 0) i + 6 else i + 5;
                    const br_d_in = src[i + 3].br;
                    if (after_if + 3 < src.len and
                        src[after_if] == .end and
                        src[after_if + 1].isPureZeroPopPush() and
                        src[after_if + 2] == .local_set and src[after_if + 2].local_set == src[i + 2].local_set and
                        ((src[after_if + 3] == .br and src[after_if + 3].br == br_d_in - 2) or
                            (br_d_in == 2 and src[after_if + 3] == .end)))
                    {
                        const cond_len: usize = matchPureCondTail(out.items);
                        if (cond_len > 0) {
                            const start = out.items.len - cond_len;
                            var cond_buf: [3]Inst = undefined;
                            @memcpy(cond_buf[0..cond_len], out.items[start..]);
                            out.items.len = start;
                            try out.append(allocator, src[i + 1]); // val_a (when cond != 0)
                            try out.append(allocator, src[after_if + 1]); // val_b (when cond == 0)
                            try out.appendSlice(allocator, cond_buf[0..cond_len]);
                            try out.append(allocator, .select);
                            try out.append(allocator, .{ .local_set = src[i + 2].local_set });
                            try out.append(allocator, .{ .br = br_d_in - 1 });
                            i = after_if;
                            changed = true;
                            continue;
                        }
                    }
                }
                // Variant 2: `if void { val_a; local.set dst; br D_in } else { br 1 } end; [unreachable;] end; val_b; local.set dst; (br D_in-2 | end)`
                if (i + 6 < src.len and
                    src[i + 1].isPureZeroPopPush() and
                    src[i + 2] == .local_set and
                    src[i + 3] == .br and src[i + 3].br >= 2 and
                    src[i + 4] == .else_branch and
                    src[i + 5] == .br and src[i + 5].br == 1 and
                    src[i + 6] == .end)
                {
                    const after_if = if (i + 7 < src.len and src[i + 7] == .unreachable_op) i + 8 else i + 7;
                    const br_d_in = src[i + 3].br;
                    if (after_if + 3 < src.len and
                        src[after_if] == .end and
                        src[after_if + 1].isPureZeroPopPush() and
                        src[after_if + 2] == .local_set and src[after_if + 2].local_set == src[i + 2].local_set and
                        ((src[after_if + 3] == .br and src[after_if + 3].br == br_d_in - 2) or
                            (br_d_in == 2 and src[after_if + 3] == .end)))
                    {
                        const cond_len: usize = matchPureCondTail(out.items);
                        if (cond_len > 0) {
                            const start = out.items.len - cond_len;
                            var cond_buf: [3]Inst = undefined;
                            @memcpy(cond_buf[0..cond_len], out.items[start..]);
                            out.items.len = start;
                            try out.append(allocator, src[i + 1]); // val_a (when cond != 0)
                            try out.append(allocator, src[after_if + 1]); // val_b (when cond == 0)
                            try out.appendSlice(allocator, cond_buf[0..cond_len]);
                            try out.append(allocator, .select);
                            try out.append(allocator, .{ .local_set = src[i + 2].local_set });
                            try out.append(allocator, .{ .br = br_d_in - 1 });
                            i = after_if;
                            changed = true;
                            continue;
                        }
                    }
                }
                // Variant 3: `if void { br 1 } else { val_a; local.set dst; br D_in } end; [unreachable;] end; val_b; local.set dst; (br D_in-2 | end)`
                if (i + 6 < src.len and
                    src[i + 1] == .br and src[i + 1].br == 1 and
                    src[i + 2] == .else_branch and
                    src[i + 3].isPureZeroPopPush() and
                    src[i + 4] == .local_set and
                    src[i + 5] == .br and src[i + 5].br >= 2 and
                    src[i + 6] == .end)
                {
                    const after_if = if (i + 7 < src.len and src[i + 7] == .unreachable_op) i + 8 else i + 7;
                    const br_d_in = src[i + 5].br;
                    if (after_if + 3 < src.len and
                        src[after_if] == .end and
                        src[after_if + 1].isPureZeroPopPush() and
                        src[after_if + 2] == .local_set and src[after_if + 2].local_set == src[i + 4].local_set and
                        ((src[after_if + 3] == .br and src[after_if + 3].br == br_d_in - 2) or
                            (br_d_in == 2 and src[after_if + 3] == .end)))
                    {
                        const cond_len: usize = matchPureCondTail(out.items);
                        if (cond_len > 0) {
                            const start = out.items.len - cond_len;
                            var cond_buf: [3]Inst = undefined;
                            @memcpy(cond_buf[0..cond_len], out.items[start..]);
                            out.items.len = start;
                            try out.append(allocator, src[after_if + 1]); // val_b (when cond != 0)
                            try out.append(allocator, src[i + 3]); // val_a (when cond == 0)
                            try out.appendSlice(allocator, cond_buf[0..cond_len]);
                            try out.append(allocator, .select);
                            try out.append(allocator, .{ .local_set = src[i + 4].local_set });
                            try out.append(allocator, .{ .br = br_d_in - 1 });
                            i = after_if;
                            changed = true;
                            continue;
                        }
                    }
                }
            }
        }

        // Form D (Z3 W31): short-circuit `A and B` tail diamond inside `block { if (A) { ... <cond B>; if void { val_a; dst; br D_in } else { br 2 } end } else { br 1 } end; [br|unreachable;] end; val_b; dst; br (D_in-3) }`:
        // -> replaces inner `if` with `val_a; val_b; <cond B>; select; local.set dst; br (D_in - 1)`!
        if (src[i] == .if_then and src[i].if_then == .void and
            ctrl_stack.items.len >= 2 and
            ctrl_stack.items[ctrl_stack.items.len - 1] == .if_then and
            ctrl_stack.items[ctrl_stack.items.len - 2] == .block and
            i + 9 < src.len and
            src[i + 1].isPureZeroPopPush() and
            src[i + 2] == .local_set and
            src[i + 3] == .br and src[i + 3].br >= 3 and
            src[i + 4] == .else_branch and
            src[i + 5] == .br and src[i + 5].br == 2 and
            src[i + 6] == .end and
            src[i + 7] == .else_branch and
            src[i + 8] == .br and src[i + 8].br == 1 and
            src[i + 9] == .end)
        {
            const after_outer = if (i + 10 < src.len and (src[i + 10] == .unreachable_op or src[i + 10] == .br)) i + 11 else i + 10;
            const br_d_in = src[i + 3].br;
            if (after_outer + 3 < src.len and
                src[after_outer] == .end and
                src[after_outer + 1].isPureZeroPopPush() and
                src[after_outer + 2] == .local_set and src[after_outer + 2].local_set == src[i + 2].local_set and
                ((src[after_outer + 3] == .br and src[after_outer + 3].br == br_d_in - 3) or
                    (br_d_in == 3 and src[after_outer + 3] == .end)))
            {
                const cond_len: usize = matchPureCondTail(out.items);
                if (cond_len > 0) {
                    const start = out.items.len - cond_len;
                    var cond_buf: [3]Inst = undefined;
                    @memcpy(cond_buf[0..cond_len], out.items[start..]);
                    out.items.len = start;
                    try out.append(allocator, src[i + 1]); // val_a (when cond B != 0)
                    try out.append(allocator, src[after_outer + 1]); // val_b (when cond B == 0)
                    try out.appendSlice(allocator, cond_buf[0..cond_len]);
                    try out.append(allocator, .select);
                    try out.append(allocator, .{ .local_set = src[i + 2].local_set });
                    try out.append(allocator, .{ .br = br_d_in - 1 });
                    i += 7;
                    changed = true;
                    continue;
                }
            }
        }

        switch (src[i]) {
            .block => try ctrl_stack.append(allocator, .block),
            .loop => try ctrl_stack.append(allocator, .loop),
            .if_then => try ctrl_stack.append(allocator, .if_then),
            .end => if (ctrl_stack.items.len > 0) {
                _ = ctrl_stack.pop();
            },
            .nop,
            .unreachable_op,
            .else_branch,
            .br,
            .br_if,
            .br_table,
            .ret,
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
        try out.append(allocator, src[i]);
        i += 1;
    }

    if (changed) {
        func.insts.clearRetainingCapacity();
        try func.insts.appendSlice(allocator, out.items);
    }
    return changed;
}

/// Z3 W30: Hoist shared trailing `local.get src; local.set dst` copies and a
/// matching `br D` (`D >= 1`) out of `if void { ... <tail> br D } else { ... <tail> br D }`.
/// Collapses duplicated `List.set` header copies (`$37=$28; $38=$29; $39=$30`) so
/// `elimTrivialBlocks` unwraps the join block and `propagateIntraBlock` eliminates
/// the loop-carried copy cycle.
fn hoistCommonIfElseTail(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const src = func.insts.items;
    if (src.len < 10) return false;

    var out: std.ArrayList(Inst) = .empty;
    defer out.deinit(allocator);
    try out.ensureTotalCapacity(allocator, src.len);

    var changed = false;
    var i: usize = 0;
    while (i < src.len) {
        if (src[i] == .if_then and src[i].if_then == .void) {
            var depth: u32 = 0;
            var else_pos: ?usize = null;
            var end_pos: ?usize = null;
            var targets_self = false;
            var p = i + 1;
            while (p < src.len) : (p += 1) {
                switch (src[p]) {
                    .block, .loop, .if_then => depth += 1,
                    .else_branch => {
                        if (depth == 0) else_pos = p;
                    },
                    .end => {
                        if (depth == 0) {
                            end_pos = p;
                            break;
                        }
                        depth -= 1;
                    },
                    .br => |k| {
                        if (k == depth) targets_self = true;
                    },
                    .br_if => |k| {
                        if (k == depth) targets_self = true;
                    },
                    .br_table => |span| {
                        for (func.brTableSlice(span)) |lbl| {
                            if (lbl == depth) {
                                targets_self = true;
                                break;
                            }
                        }
                    },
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
            if (!targets_self and else_pos != null and end_pos != null) {
                const ep = else_pos.?;
                const endp = end_pos.?;
                if (ep >= i + 4 and endp >= ep + 4 and
                    src[ep - 1] == .br and src[endp - 1] == .br and
                    src[ep - 1].br == src[endp - 1].br and src[ep - 1].br >= 1)
                {
                    const br_d = src[ep - 1].br;
                    var t_end = ep - 1;
                    var f_end = endp - 1;
                    while (t_end >= i + 3 and f_end >= ep + 3 and
                        src[t_end - 2] == .local_get and src[t_end - 1] == .local_set and
                        src[f_end - 2] == .local_get and src[f_end - 1] == .local_set and
                        src[t_end - 2].local_get == src[f_end - 2].local_get and
                        src[t_end - 1].local_set == src[f_end - 1].local_set)
                    {
                        t_end -= 2;
                        f_end -= 2;
                    }
                    if (t_end < ep - 1) {
                        const then_body = src[i + 1 .. t_end];
                        const else_body = src[ep + 1 .. f_end];
                        const shared_tail = src[t_end .. ep - 1];
                        if (then_body.len == 0 and else_body.len == 0) {
                            try out.append(allocator, .drop);
                        } else {
                            try out.append(allocator, .{ .if_then = .void });
                            try out.appendSlice(allocator, then_body);
                            if (else_body.len > 0) {
                                try out.append(allocator, .else_branch);
                                try out.appendSlice(allocator, else_body);
                            }
                            try out.append(allocator, .end);
                        }
                        try out.appendSlice(allocator, shared_tail);
                        try out.append(allocator, .{ .br = br_d - 1 });
                        var next_i = endp + 1;
                        if (next_i < src.len and src[next_i] == .unreachable_op) next_i += 1;
                        i = next_i;
                        changed = true;
                        continue;
                    }
                } else if (ep >= i + 3 and endp >= ep + 3) {
                    // Case B (fallthrough `if/else`, no trailing `br`): hoist shared trailing
                    // `local.get src; local.set dst` copies after `end`.
                    var t_end = ep;
                    var f_end = endp;
                    while (t_end >= i + 3 and f_end >= ep + 3 and
                        src[t_end - 2] == .local_get and src[t_end - 1] == .local_set and
                        src[f_end - 2] == .local_get and src[f_end - 1] == .local_set and
                        src[t_end - 2].local_get == src[f_end - 2].local_get and
                        src[t_end - 1].local_set == src[f_end - 1].local_set)
                    {
                        t_end -= 2;
                        f_end -= 2;
                    }
                    if (t_end < ep) {
                        const then_body = src[i + 1 .. t_end];
                        const else_body = src[ep + 1 .. f_end];
                        const shared_tail = src[t_end..ep];
                        if (then_body.len == 0 and else_body.len == 0) {
                            try out.append(allocator, .drop);
                        } else {
                            try out.append(allocator, .{ .if_then = .void });
                            try out.appendSlice(allocator, then_body);
                            if (else_body.len > 0) {
                                try out.append(allocator, .else_branch);
                                try out.appendSlice(allocator, else_body);
                            }
                            try out.append(allocator, .end);
                        }
                        try out.appendSlice(allocator, shared_tail);
                        i = endp + 1;
                        changed = true;
                        continue;
                    }
                }
            }
        }
        try out.append(allocator, src[i]);
        i += 1;
    }

    if (changed) {
        func.insts.clearRetainingCapacity();
        try func.insts.appendSlice(allocator, out.items);
    }
    return changed;
}

fn matchPureCondTail(items: []const Inst) usize {
    const n = items.len;
    if (n >= 3 and items[n - 3].isPureZeroPopPush() and items[n - 2].isPureZeroPopPush() and
        items[n - 1].isI32BoolCmp() and items[n - 1].simple != Op.i32_eqz and items[n - 1].simple != Op.i64_eqz)
    {
        return 3;
    }
    if (n >= 2 and items[n - 2].isPureZeroPopPush() and items[n - 1] == .simple and
        (items[n - 1].simple == Op.i32_eqz or items[n - 1].simple == Op.i64_eqz))
    {
        return 2;
    }
    if (n >= 1 and items[n - 1] == .local_get) {
        return 1;
    }
    return 0;
}

/// Exact structured backward-liveness dead-write elimination over `WasmIR.Func`.
///
/// Computes exact live-local bitsets backwards through structured `block`/`loop`/
/// `if`/`else`/`end` regions (with exact loop-header fixed-point iteration) and
/// converts any `local.set x` where `x` is dead after the write to `drop`, and
/// any dead `local.tee x` to `nop`. Subsequent peephole rounds fold the newly
/// exposed `drop`s into zero-cost deletions.
fn eliminateDeadWritesLiveness(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const n_locals = func.local_types.items.len;
    const insts = func.insts.items;
    if (n_locals == 0 or n_locals > 8192 or insts.len == 0) return false;

    const words = (n_locals + 63) / 64;
    const match_open = try allocator.alloc(u32, insts.len);
    defer allocator.free(match_open);
    @memset(match_open, std.math.maxInt(u32));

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
                const open_pc = open_stack.items[open_stack.items.len - 1];
                match_else[open_pc] = @intCast(pc);
            },
            .end => {
                if (open_stack.items.len == 0) {
                    // Function-terminating `end`.
                    if (pc + 1 != insts.len) return false;
                } else {
                    const open_pc = open_stack.pop().?;
                    match_open[pc] = open_pc;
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

    var ctx: LivenessCtx = .{
        .allocator = allocator,
        .func = func,
        .words = words,
        .match_open = match_open,
        .match_else = match_else,
        .slab = .empty,
        .targets = .empty,
        .changed = false,
    };
    defer ctx.slab.deinit(allocator);
    defer ctx.targets.deinit(allocator);
    try ctx.slab.ensureTotalCapacity(allocator, words * 32);

    const func_exit_off = try ctx.pushZero();
    try ctx.targets.append(allocator, func_exit_off);

    const live_off = try ctx.pushZero();

    const body_end = if (insts[insts.len - 1] == .end) insts.len - 1 else insts.len;
    try ctx.solveRange(0, body_end, live_off, true, 0);
    return ctx.changed;
}

const LivenessCtx = struct {
    allocator: Allocator,
    func: *WasmIR.Func,
    words: usize,
    match_open: []const u32,
    match_else: []const u32,
    slab: std.ArrayList(u64),
    targets: std.ArrayList(usize),
    changed: bool,

    fn pushZero(self: *LivenessCtx) Allocator.Error!usize {
        const off = self.slab.items.len;
        try self.slab.resize(self.allocator, off + self.words);
        @memset(self.slab.items[off .. off + self.words], 0);
        return off;
    }

    fn pushCopy(self: *LivenessCtx, src_off: usize) Allocator.Error!usize {
        const off = self.slab.items.len;
        try self.slab.resize(self.allocator, off + self.words);
        @memcpy(self.slab.items[off .. off + self.words], self.slab.items[src_off .. src_off + self.words]);
        return off;
    }

    fn copyOff(self: *LivenessCtx, dst_off: usize, src_off: usize) void {
        @memcpy(self.slab.items[dst_off .. dst_off + self.words], self.slab.items[src_off .. src_off + self.words]);
    }

    fn fillOff(self: *LivenessCtx, dst_off: usize, val: u64) void {
        @memset(self.slab.items[dst_off .. dst_off + self.words], val);
    }

    fn orIntoOff(self: *LivenessCtx, dst_off: usize, src_off: usize) bool {
        const dst = self.slab.items[dst_off .. dst_off + self.words];
        const src = self.slab.items[src_off .. src_off + self.words];
        var added = false;
        for (dst, src) |*d, s| {
            const next = d.* | s;
            if (next != d.*) {
                d.* = next;
                added = true;
            }
        }
        return added;
    }

    fn solveRange(
        self: *LivenessCtx,
        start: usize,
        end: usize,
        live_off: usize,
        mutate: bool,
        loop_depth: u32,
    ) Allocator.Error!void {
        const insts = self.func.insts.items;
        var pc = end;
        while (pc > start) {
            pc -= 1;
            switch (insts[pc]) {
                .end => {
                    const open_pc = self.match_open[pc];
                    if (open_pc == std.math.maxInt(u32)) continue;
                    const slab_mark = self.slab.items.len;
                    defer self.slab.items.len = slab_mark;
                    switch (insts[open_pc]) {
                        .block => {
                            const target_live = try self.pushCopy(live_off);
                            try self.targets.append(self.allocator, target_live);
                            defer _ = self.targets.pop();
                            try self.solveRange(open_pc + 1, pc, live_off, mutate, loop_depth);
                        },
                        .if_then => {
                            const live_after = try self.pushCopy(live_off);
                            try self.targets.append(self.allocator, live_after);
                            defer _ = self.targets.pop();

                            const else_pc = self.match_else[open_pc];
                            if (else_pc != std.math.maxInt(u32)) {
                                const live_then = try self.pushCopy(live_after);
                                const live_else = try self.pushCopy(live_after);
                                try self.solveRange(else_pc + 1, pc, live_else, mutate, loop_depth);
                                try self.solveRange(open_pc + 1, else_pc, live_then, mutate, loop_depth);
                                self.copyOff(live_off, live_then);
                                _ = self.orIntoOff(live_off, live_else);
                            } else {
                                const live_then = try self.pushCopy(live_after);
                                try self.solveRange(open_pc + 1, pc, live_then, mutate, loop_depth);
                                self.copyOff(live_off, live_then);
                                _ = self.orIntoOff(live_off, live_after);
                            }
                        },
                        .loop => {
                            const live_after = try self.pushCopy(live_off);
                            const header_live = try self.pushZero();
                            const body_live = try self.pushZero();

                            if (loop_depth >= 16) {
                                self.fillOff(header_live, ~@as(u64, 0));
                            } else {
                                var iter: u32 = 0;
                                while (iter < 16) : (iter += 1) {
                                    self.copyOff(body_live, live_after);
                                    try self.targets.append(self.allocator, header_live);
                                    const err_res = self.solveRange(open_pc + 1, pc, body_live, false, loop_depth + 1);
                                    _ = self.targets.pop();
                                    try err_res;
                                    if (!self.orIntoOff(header_live, body_live)) break;
                                } else {
                                    self.fillOff(header_live, ~@as(u64, 0));
                                }
                            }

                            if (mutate) {
                                self.copyOff(body_live, live_after);
                                try self.targets.append(self.allocator, header_live);
                                const err_res = self.solveRange(open_pc + 1, pc, body_live, true, loop_depth + 1);
                                _ = self.targets.pop();
                                try err_res;
                                self.copyOff(live_off, body_live);
                            } else {
                                self.copyOff(live_off, header_live);
                            }
                        },
                        .nop,
                        .unreachable_op,
                        .else_branch,
                        .end,
                        .br,
                        .br_if,
                        .br_table,
                        .ret,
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
                        => unreachable, // match_open only pairs with block, if_then, or loop
                    }
                    pc = open_pc;
                },
                .ret, .unreachable_op => {
                    self.fillOff(live_off, 0);
                },
                .br => |depth| {
                    if (depth < self.targets.items.len) {
                        self.copyOff(live_off, self.targets.items[self.targets.items.len - 1 - depth]);
                    } else {
                        self.fillOff(live_off, ~@as(u64, 0));
                    }
                },
                .br_if => |depth| {
                    if (depth < self.targets.items.len) {
                        _ = self.orIntoOff(live_off, self.targets.items[self.targets.items.len - 1 - depth]);
                    } else {
                        self.fillOff(live_off, ~@as(u64, 0));
                    }
                },
                .br_table => |span| {
                    self.fillOff(live_off, 0);
                    for (self.func.brTableSlice(span)) |lbl| {
                        if (lbl < self.targets.items.len) {
                            _ = self.orIntoOff(live_off, self.targets.items[self.targets.items.len - 1 - lbl]);
                        } else {
                            self.fillOff(live_off, ~@as(u64, 0));
                        }
                    }
                },
                .local_get => |loc| {
                    self.slab.items[live_off + (loc >> 6)] |= @as(u64, 1) << @as(u6, @truncate(loc));
                },
                .local_set => |loc| {
                    const mask = @as(u64, 1) << @as(u6, @truncate(loc));
                    if ((self.slab.items[live_off + (loc >> 6)] & mask) == 0) {
                        if (mutate) {
                            insts[pc] = .drop;
                            self.changed = true;
                        }
                    } else {
                        self.slab.items[live_off + (loc >> 6)] &= ~mask;
                    }
                },
                .local_tee => |loc| {
                    const mask = @as(u64, 1) << @as(u6, @truncate(loc));
                    if ((self.slab.items[live_off + (loc >> 6)] & mask) == 0) {
                        if (mutate) {
                            insts[pc] = .nop;
                            self.changed = true;
                        }
                    } else {
                        self.slab.items[live_off + (loc >> 6)] &= ~mask;
                    }
                },
                .nop,
                .block,
                .loop,
                .if_then,
                .else_branch,
                .call,
                .call_indirect,
                .drop,
                .select,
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
    }
};

/// Replace writes to locals that are never read anywhere in the function:
/// - `local.tee x` with `reads[x] == 0` -> delete
/// - `local.set x` with `reads[x] == 0` -> `drop` (folded away next pass if leaf)
fn eliminateDeadLocalWrites(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!bool {
    const read_counts = try countLocalReads(allocator, func);
    defer allocator.free(read_counts);

    var changed = false;
    var write_idx: usize = 0;
    for (func.insts.items) |inst| {
        switch (inst) {
            .local_tee => |loc| {
                if (read_counts[loc] == 0) {
                    changed = true;
                    continue;
                }
            },
            .local_set => |loc| {
                if (read_counts[loc] == 0) {
                    func.insts.items[write_idx] = .drop;
                    write_idx += 1;
                    changed = true;
                    continue;
                }
            },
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
        func.insts.items[write_idx] = inst;
        write_idx += 1;
    }
    func.insts.items.len = write_idx;
    return changed;
}

/// Strip the `__stack_pointer` shadow-stack prologue and epilogue when optimization
/// removed every use of the frame pointer local inside the function body.
fn eliminateUnusedStackFrame(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!void {
    if (func.frame_bytes == 0) return;
    const insts = func.insts.items;
    if (insts.len < 8) return;
    if (insts[0] != .global_get) return;

    var frame_c: i32 = 0;
    var fp: u32 = 0;
    var fp_write_pc: usize = 0;
    var after_fp_pc: usize = 0;

    if (insts[1] == .local_tee) {
        frame_c = 0;
        fp = insts[1].local_tee;
        fp_write_pc = 1;
        after_fp_pc = 2;
    } else if (isPlainI32Const(insts[1])) |fc| {
        if (fc < 0 or insts[2] != .simple or insts[2].simple != Op.i32_sub or insts[3] != .local_tee) return;
        frame_c = fc;
        fp = insts[3].local_tee;
        fp_write_pc = 3;
        after_fp_pc = 4;
    } else {
        return;
    }
    if (fp < func.param_count) return;

    var prologue_len: usize = 0;
    var scratch_bytes: i32 = 0;
    if (after_fp_pc < insts.len and insts[after_fp_pc] == .global_set) {
        prologue_len = after_fp_pc + 1;
    } else if (after_fp_pc + 2 < insts.len) {
        const sc = isPlainI32Const(insts[after_fp_pc]) orelse return;
        if (sc <= 0 or insts[after_fp_pc + 1] != .simple or insts[after_fp_pc + 1].simple != Op.i32_sub or insts[after_fp_pc + 2] != .global_set) return;
        scratch_bytes = sc;
        prologue_len = after_fp_pc + 3;
    } else {
        return;
    }

    if (@as(i64, frame_c) + @as(i64, scratch_bytes) != @as(i64, func.frame_bytes)) return;

    var ep_start: ?usize = null;
    const ep_len: usize = if (frame_c == 0) 2 else 4;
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
                (isPlainI32Const(insts[k + 1]) orelse -1) == frame_c and
                insts[k + 2] == .simple and insts[k + 2].simple == Op.i32_add and
                insts[k + 3] == .global_set)
            {
                ep_start = k;
                break;
            }
        }
    }
    const ep = ep_start orelse return;

    // Verify `$fp` is never referenced anywhere outside prologue [fp_write_pc] and epilogue [ep].
    for (insts, 0..) |inst, idx| {
        if (idx == fp_write_pc or idx == ep) continue;
        switch (inst) {
            .local_get, .local_set, .local_tee => |loc| {
                if (loc == fp) return;
            },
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

    var out: std.ArrayList(Inst) = .empty;
    defer out.deinit(allocator);
    try out.ensureTotalCapacity(allocator, insts.len - prologue_len - ep_len);
    out.appendSliceAssumeCapacity(insts[prologue_len..ep]);
    out.appendSliceAssumeCapacity(insts[ep + ep_len ..]);
    func.insts.clearRetainingCapacity();
    try func.insts.appendSlice(allocator, out.items);
    func.frame_bytes = 0;
}

/// Remove unreferenced declared locals and renumber surviving locals grouped by
/// `ValType` so local preambles have at most one run per value type and LEB128
/// local indices stay compact.
fn compactLocals(allocator: Allocator, func: *WasmIR.Func) Allocator.Error!void {
    const total = func.local_types.items.len;
    if (total <= func.param_count) return;

    const used = try allocator.alloc(bool, total);
    defer allocator.free(used);
    @memset(used, false);
    for (0..func.param_count) |p| used[p] = true;

    for (func.insts.items) |inst| {
        switch (inst) {
            .local_get, .local_set, .local_tee => |loc| used[loc] = true,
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

    const remap = try allocator.alloc(u32, total);
    defer allocator.free(remap);
    var new_types: std.ArrayList(ValType) = .empty;
    defer new_types.deinit(allocator);
    try new_types.ensureTotalCapacity(allocator, total);

    for (0..func.param_count) |p| {
        remap[p] = @intCast(p);
        new_types.appendAssumeCapacity(func.local_types.items[p]);
    }

    const type_order = [_]ValType{ .i32, .i64, .f32, .f64, .v128 };
    for (type_order) |vt| {
        for (func.param_count..total) |loc| {
            if (!used[loc] or func.local_types.items[loc] != vt) continue;
            remap[loc] = @intCast(new_types.items.len);
            new_types.appendAssumeCapacity(vt);
        }
    }

    for (func.insts.items) |*inst| {
        switch (inst.*) {
            .local_get => |*loc| loc.* = remap[loc.*],
            .local_set => |*loc| loc.* = remap[loc.*],
            .local_tee => |*loc| loc.* = remap[loc.*],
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

    func.local_types.clearRetainingCapacity();
    try func.local_types.appendSlice(allocator, new_types.items);
}
