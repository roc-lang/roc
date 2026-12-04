//! Control-flow analysis and constant-local discovery for WebAssembly LIR lowering.
//!
//! Provides exact, exhaustive `CFStmt` analyses used by `WasmCodeGen` when
//! `optimize_wasm` is enabled:
//! - `stmtCanJumpTo`: exact reachability check deciding whether a `.join` is a
//!   loop (`j.body` jumps back to `j.id`) or an acyclic diamond, enabling
//!   zero-flag structured lowering (Z3 W1).
//! - `analyzeBrTableSwitch`: dense `br_table` jump-table planning for
//!   `switch_stmt` with `>= 3` arms and `span < 64` (Z3 W3).
//! - `collectConstIntLocals`: sound single-definition integer literal map per
//!   procedure enabling constant-multiplier overflow checks (Z3 W6, W9).

const std = @import("std");
const Allocator = std.mem.Allocator;
const lir = @import("lir");
const LIR = lir.LIR;
const LirStore = lir.LirStore;
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const JoinPointId = LIR.JoinPointId;
const LocalId = LIR.LocalId;
const ValType = @import("WasmModule.zig").ValType;

/// Maximum dense `br_table` span (`max_val - min_val`, so table has at most 64 entries).
pub const max_br_table_span: u64 = 63;

/// Minimum explicit branches required before emitting a `br_table` jump table.
pub const min_br_table_branches: usize = 3;

/// Planned dense `br_table` dispatch for a `switch_stmt`.
pub const BrTablePlan = struct {
    /// Minimum branch value (subtracted from the switch condition).
    min_val: u64,
    /// Number of entries in `entries[0..table_len]` (`<= 64`).
    table_len: u32,
    /// Per-slot target depth inside the innermost `$b_def` block:
    /// `0` = default arm, `k + 1` = explicit branch `k`.
    entries: [max_br_table_span + 1]u32,
};

/// Exact check whether `root` (bounded by `stop`) contains any `.jump` to `target_jp`.
/// Uses an explicit worklist (no recursion) and exhaustively covers every `CFStmt` variant.
pub fn stmtCanJumpTo(
    allocator: Allocator,
    store: *const LirStore,
    root: CFStmtId,
    target_jp: JoinPointId,
    stop: ?CFStmtId,
) Allocator.Error!bool {
    const Entry = struct { id: CFStmtId, stop: ?CFStmtId };
    var work: std.ArrayList(Entry) = .empty;
    defer work.deinit(allocator);
    var visited: std.AutoHashMapUnmanaged(u32, void) = .empty;
    defer visited.deinit(allocator);

    try work.append(allocator, .{ .id = root, .stop = stop });

    while (work.pop()) |item| {
        if (item.stop) |s| {
            if (item.id == s) continue;
        }
        const key: u32 = @backingInt(item.id);
        const gop = try visited.getOrPut(allocator, key);
        if (gop.found_existing) continue;

        const stmt = store.getCFStmt(item.id);
        switch (stmt) {
            .jump => |jmp| {
                if (jmp.target == target_jp) return true;
            },
            .join => |j| {
                try work.append(allocator, .{ .id = j.remainder, .stop = item.stop });
                try work.append(allocator, .{ .id = j.body, .stop = item.stop });
            },
            .switch_stmt => |sw| {
                const branch_stop = sw.continuation orelse item.stop;
                if (sw.continuation) |cont| {
                    try work.append(allocator, .{ .id = cont, .stop = item.stop });
                }
                try work.append(allocator, .{ .id = sw.default_branch, .stop = branch_stop });
                const branches = store.getCFSwitchBranches(sw.branches);
                for (0..branches.len) |i| {
                    try work.append(allocator, .{ .id = GuardedList.at(branches, i).body, .stop = branch_stop });
                }
            },
            .switch_initialized_payload => |sw| {
                try work.append(allocator, .{ .id = sw.initialized_branch, .stop = item.stop });
                try work.append(allocator, .{ .id = sw.uninitialized_branch, .stop = item.stop });
            },
            .str_match => |sm| {
                try work.append(allocator, .{ .id = sm.on_match, .stop = item.stop });
                try work.append(allocator, .{ .id = sm.on_miss, .stop = item.stop });
            },
            .str_match_set => |sms| {
                try work.append(allocator, .{ .id = sms.on_miss, .stop = item.stop });
                const arms = store.getStrMatchArms(sms.arms);
                for (0..arms.len) |i| {
                    try work.append(allocator, .{ .id = GuardedList.at(arms, i).on_match, .stop = item.stop });
                }
            },
            .assign_call => |ac| {
                if (store.stmtRowOrDefault(ac.extra).frame_call == .ordinary) {
                    try work.append(allocator, .{ .id = ac.next, .stop = item.stop });
                }
            },
            .init_uninitialized => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .assign_ref => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .assign_literal => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .assign_call_erased => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .assign_packed_erased_fn => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .assign_low_level => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .assign_list => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .assign_struct => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .assign_tag => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .store_struct => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .store_tag => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .set_local => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .debug => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .expect => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .dyn => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .incref => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .decref => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .decref_if_initialized => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .free => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            inline .arena_enter, .arena_exit => |s| try work.append(allocator, .{ .id = s.next, .stop = item.stop }),
            .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    return false;
}

/// Analyze `switch_stmt` branches for a dense `br_table` jump table (Z3 W3).
/// Returns `null` when fewer than `min_br_table_branches` arms exist, the
/// condition is not `i32`/`i64`, or `max_val - min_val > max_br_table_span`.
pub fn analyzeBrTableSwitch(store: *const LirStore, branches_span: LIR.CFSwitchBranchSpan, cond_vt: ValType) ?BrTablePlan {
    if (cond_vt != .i32 and cond_vt != .i64) return null;
    const branches = store.getCFSwitchBranches(branches_span);
    if (branches.len < min_br_table_branches) return null;

    var min_v: u64 = std.math.maxInt(u64);
    var max_v: u64 = 0;
    for (0..branches.len) |i| {
        const raw: u64 = GuardedList.at(branches, i).value;
        const v: u64 = if (cond_vt == .i32) @as(u32, @truncate(raw)) else raw;
        if (v < min_v) min_v = v;
        if (v > max_v) max_v = v;
    }

    const span = max_v - min_v;
    if (span > max_br_table_span) return null;

    var plan: BrTablePlan = .{
        .min_val = min_v,
        .table_len = @intCast(span + 1),
        .entries = @splat(0),
    };
    for (0..branches.len) |i| {
        const raw: u64 = GuardedList.at(branches, i).value;
        const v: u64 = if (cond_vt == .i32) @as(u32, @truncate(raw)) else raw;
        const slot: usize = @intCast(v - min_v);
        // Preserve first-match semantics if a value repeats.
        if (plan.entries[slot] == 0) {
            plan.entries[slot] = @intCast(i + 1);
        }
    }
    return plan;
}

/// Compile-time constant integer state for one procedure local.
pub const ConstLocalState = union(enum) {
    unset,
    constant: i128,
    non_constant,
};

/// Collect every procedure local that is provably assigned a single compile-time
/// integer literal and never written anywhere else (not a param, join param,
/// `set_local` target, or any other definition).
pub fn collectConstIntLocals(
    allocator: Allocator,
    store: *const LirStore,
    proc: LIR.LirProcSpec,
    out: *std.AutoHashMapUnmanaged(u32, ConstLocalState),
) Allocator.Error!void {
    out.clearRetainingCapacity();
    const root = proc.body.get() orelse return;

    const markNonConst = struct {
        fn mark(alloc: Allocator, map: *std.AutoHashMapUnmanaged(u32, ConstLocalState), id: LocalId) Allocator.Error!void {
            try map.put(alloc, @backingInt(id), .non_constant);
        }
    }.mark;

    const args = store.getLocalSpan(proc.args);
    for (0..args.len) |i| {
        try markNonConst(allocator, out, GuardedList.at(args, i));
    }
    if (proc.dyn_result.get()) |dr| {
        try markNonConst(allocator, out, dr);
    }

    var work: std.ArrayList(CFStmtId) = .empty;
    defer work.deinit(allocator);
    var visited: std.AutoHashMapUnmanaged(u32, void) = .empty;
    defer visited.deinit(allocator);
    const CopyEdge = struct { target: u32, source: u32 };
    var copy_edges: std.ArrayList(CopyEdge) = .empty;
    defer copy_edges.deinit(allocator);

    try work.append(allocator, root);
    while (work.pop()) |stmt_id| {
        const key: u32 = @backingInt(stmt_id);
        const gop = try visited.getOrPut(allocator, key);
        if (gop.found_existing) continue;

        const stmt = store.getCFStmt(stmt_id);
        switch (stmt) {
            .assign_literal => |al| {
                const lkey: u32 = @backingInt(al.target);
                const maybe_val: ?i128 = switch (al.value) {
                    .i64_literal => |lit| if (lit.layout_idx == .u64)
                        @as(i128, @as(u64, @bitCast(lit.value)))
                    else
                        @as(i128, lit.value),
                    .i128_literal => |row| store.stmtRow(row).value,
                    .f64_literal, .f32_literal, .dec_literal, .str_literal, .static_data, .bytes_literal, .proc_ref => null,
                };
                if (maybe_val) |v| {
                    const entry = try out.getOrPut(allocator, lkey);
                    if (!entry.found_existing or entry.value_ptr.* == .unset) {
                        entry.value_ptr.* = .{ .constant = v };
                    } else {
                        entry.value_ptr.* = .non_constant;
                    }
                } else {
                    try markNonConst(allocator, out, al.target);
                }
                try work.append(allocator, al.next);
            },
            .init_uninitialized => |s| {
                try markNonConst(allocator, out, s.target);
                try work.append(allocator, s.next);
            },
            .assign_ref => |s| {
                if (s.op.kind == .local) {
                    const lkey: u32 = @backingInt(s.target);
                    const entry = try out.getOrPut(allocator, lkey);
                    if (!entry.found_existing) {
                        entry.value_ptr.* = .unset;
                        try copy_edges.append(allocator, .{ .target = lkey, .source = @backingInt(s.op.source) });
                    } else {
                        entry.value_ptr.* = .non_constant;
                    }
                } else {
                    try markNonConst(allocator, out, s.target);
                }
                try work.append(allocator, s.next);
            },
            .assign_call => |s| {
                try markNonConst(allocator, out, s.target);
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try work.append(allocator, s.next);
                }
            },
            .assign_call_erased => |s| {
                try markNonConst(allocator, out, s.target);
                try work.append(allocator, s.next);
            },
            .assign_packed_erased_fn => |s| {
                try markNonConst(allocator, out, s.target);
                try work.append(allocator, s.next);
            },
            .assign_low_level => |s| {
                try markNonConst(allocator, out, s.target);
                try work.append(allocator, s.next);
            },
            .assign_list => |s| {
                try markNonConst(allocator, out, s.target);
                try work.append(allocator, s.next);
            },
            .assign_struct => |s| {
                try markNonConst(allocator, out, s.target);
                try work.append(allocator, s.next);
            },
            .assign_tag => |s| {
                try markNonConst(allocator, out, s.target);
                try work.append(allocator, s.next);
            },
            .set_local => |s| {
                try markNonConst(allocator, out, s.target);
                try work.append(allocator, s.next);
            },
            .dyn => |s| {
                if (s.target) |t| try markNonConst(allocator, out, t);
                try work.append(allocator, s.next);
            },
            .store_struct => |s| try work.append(allocator, s.next),
            .store_tag => |s| try work.append(allocator, s.next),
            .debug => |s| try work.append(allocator, s.next),
            .expect => |s| try work.append(allocator, s.next),
            .incref => |s| try work.append(allocator, s.next),
            .decref => |s| try work.append(allocator, s.next),
            .decref_if_initialized => |s| try work.append(allocator, s.next),
            .free => |s| try work.append(allocator, s.next),
            inline .arena_enter, .arena_exit => |s| try work.append(allocator, s.next),
            .join => |j| {
                const jp_params = store.getLocalSpan(j.params);
                for (0..jp_params.len) |i| {
                    try markNonConst(allocator, out, GuardedList.at(jp_params, i));
                }
                try work.append(allocator, j.remainder);
                try work.append(allocator, j.body);
            },
            .switch_stmt => |sw| {
                if (sw.continuation) |cont| try work.append(allocator, cont);
                try work.append(allocator, sw.default_branch);
                const branches = store.getCFSwitchBranches(sw.branches);
                for (0..branches.len) |i| {
                    try work.append(allocator, GuardedList.at(branches, i).body);
                }
            },
            .switch_initialized_payload => |sw| {
                try work.append(allocator, sw.initialized_branch);
                try work.append(allocator, sw.uninitialized_branch);
            },
            .str_match => |sm| {
                const sm_data = store.stmtRow(sm.data);
                const steps = store.getStrMatchSteps(sm_data.steps);
                for (0..steps.len) |i| {
                    switch (GuardedList.at(steps, i).capture) {
                        .discard => {},
                        .view => |cap| try markNonConst(allocator, out, cap),
                    }
                }
                try work.append(allocator, sm.on_match);
                try work.append(allocator, sm.on_miss);
            },
            .str_match_set => |sms| {
                try work.append(allocator, sms.on_miss);
                const arms = store.getStrMatchArms(sms.arms);
                for (0..arms.len) |i| {
                    const arm = GuardedList.at(arms, i);
                    const steps = store.getStrMatchSteps(arm.steps);
                    for (0..steps.len) |si| {
                        switch (GuardedList.at(steps, si).capture) {
                            .discard => {},
                            .view => |cap| try markNonConst(allocator, out, cap),
                        }
                    }
                    try work.append(allocator, arm.on_match);
                }
            },
            .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }

    // Propagate constants through single-definition `assign_ref(.local)` chains.
    var prop_round: usize = 0;
    while (prop_round < 4) : (prop_round += 1) {
        var changed = false;
        for (copy_edges.items) |edge| {
            const dst_ptr = out.getPtr(edge.target) orelse continue;
            if (dst_ptr.* != .unset) continue;
            if (out.get(edge.source)) |src_state| {
                if (src_state == .constant) {
                    dst_ptr.* = src_state;
                    changed = true;
                }
            }
        }
        if (!changed) break;
    }
}

/// Exact check whether `root` contains any direct `.assign_call` targeting `proc_id`.
/// Uses an explicit worklist and exhaustively covers every `CFStmt` variant.
pub fn procIsSelfRecursive(
    allocator: Allocator,
    store: *const LirStore,
    proc_id: LIR.LirProcSpecId,
    root: CFStmtId,
) Allocator.Error!bool {
    var work: std.ArrayList(CFStmtId) = .empty;
    defer work.deinit(allocator);
    var visited: std.AutoHashMapUnmanaged(u32, void) = .empty;
    defer visited.deinit(allocator);

    try work.append(allocator, root);
    while (work.pop()) |stmt_id| {
        const key: u32 = @backingInt(stmt_id);
        const gop = try visited.getOrPut(allocator, key);
        if (gop.found_existing) continue;

        switch (store.getCFStmt(stmt_id)) {
            .assign_call => |s| {
                if (s.proc == proc_id) return true;
                if (store.stmtRowOrDefault(s.extra).frame_call == .ordinary) {
                    try work.append(allocator, s.next);
                }
            },
            .assign_literal => |s| try work.append(allocator, s.next),
            .init_uninitialized => |s| try work.append(allocator, s.next),
            .assign_ref => |s| try work.append(allocator, s.next),
            .assign_call_erased => |s| try work.append(allocator, s.next),
            .assign_packed_erased_fn => |s| try work.append(allocator, s.next),
            .assign_low_level => |s| try work.append(allocator, s.next),
            .assign_list => |s| try work.append(allocator, s.next),
            .assign_struct => |s| try work.append(allocator, s.next),
            .assign_tag => |s| try work.append(allocator, s.next),
            .set_local => |s| try work.append(allocator, s.next),
            .dyn => |s| try work.append(allocator, s.next),
            .store_struct => |s| try work.append(allocator, s.next),
            .store_tag => |s| try work.append(allocator, s.next),
            .debug => |s| try work.append(allocator, s.next),
            .expect => |s| try work.append(allocator, s.next),
            .incref => |s| try work.append(allocator, s.next),
            .decref => |s| try work.append(allocator, s.next),
            .decref_if_initialized => |s| try work.append(allocator, s.next),
            .free => |s| try work.append(allocator, s.next),
            inline .arena_enter, .arena_exit => |s| try work.append(allocator, s.next),
            .join => |j| {
                try work.append(allocator, j.remainder);
                try work.append(allocator, j.body);
            },
            .switch_stmt => |sw| {
                if (sw.continuation) |cont| try work.append(allocator, cont);
                try work.append(allocator, sw.default_branch);
                const branches = store.getCFSwitchBranches(sw.branches);
                for (0..branches.len) |i| {
                    try work.append(allocator, GuardedList.at(branches, i).body);
                }
            },
            .switch_initialized_payload => |sw| {
                try work.append(allocator, sw.initialized_branch);
                try work.append(allocator, sw.uninitialized_branch);
            },
            .str_match => |sm| {
                try work.append(allocator, sm.on_match);
                try work.append(allocator, sm.on_miss);
            },
            .str_match_set => |sms| {
                try work.append(allocator, sms.on_miss);
                const arms = store.getStrMatchArms(sms.arms);
                for (0..arms.len) |i| {
                    try work.append(allocator, GuardedList.at(arms, i).on_match);
                }
            },
            .jump, .ret, .crash, .expect_err, .runtime_error, .comptime_exhaustiveness_failed => {},
        }
    }
    return false;
}
