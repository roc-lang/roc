//! Decides the result of a call a procedure returns, where the procedure can
//! then hand its own parameter back.
//!
//! `step = |s, x| push(s.items, x)` returns what `push` returns. When `push`
//! fails and leaves the list whole, it can hand it back (design.md
//! "Outcome-Conditioned Argument Restitution"), and `step` could then hand all
//! of `s` back to a caller that still needs it. On the other outcomes `step`
//! must release the rest of `s`. Nothing in `step` runs after the call to tell
//! the two apart, so this pass has it switch on the result and return it from
//! each arm, which gives ARC a place for each.
//!
//! The switch is added where the callee can update a part of what the caller was
//! given in place, and the caller has more than that part to hand back or
//! release: the call takes a field of a parameter, a record that holds some of
//! a parameter's parts, or a whole parameter beside which the caller has
//! another. A call that takes every parameter whole needs no switch: its
//! callee's outcomes are the caller's.
//!
//! A call in a recursive group replaces its caller's frame, and so does an
//! erased call the callee may leave for its caller to make (`tail_drive.zig`).
//! Reading the result would keep the frame, and with it a stack that grows with
//! the recursion, so such calls stay as they are.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;

/// A direct call whose result its procedure returns at once.
pub const Call = struct {
    proc: LIR.LirProcSpecId,
    stmt: CFStmtId,
};

/// Whether the results of `proc` say which of several outcomes came back in a
/// value that can carry units.
pub fn hasOutcomes(store: *const LirStore, layouts: *const layout_mod.Store, target: LIR.LocalId) bool {
    const value = store.getLocal(target);
    if (value.dyn != null or value.product != .none) return false;
    const result = layouts.getLayout(value.layout_idx);
    return result.tag == .tag_union and layouts.getTagUnionInfo(result).variants.len >= 2 and layouts.layoutContainsRefcounted(result);
}

/// Switch on the result of each of `calls` that needs its procedure's frame for
/// nothing else. The calls of one procedure lie together.
pub fn run(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store, calls: []const Call) Allocator.Error!void {
    if (calls.len == 0) return;
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const graph = try CallGraph.init(arena.allocator(), store, calls);
    var added = std.ArrayList(LIR.LocalId).empty;
    defer added.deinit(allocator);
    for (calls, 0..) |call, index| {
        if (graph.keepsFrame(store, call)) try added.append(allocator, try decide(allocator, store, layouts, call.stmt));
        if (index + 1 < calls.len and calls[index + 1].proc == call.proc) continue;
        try BodyClone.addFrameLocals(allocator, store, call.proc, added.items);
        added.clearRetainingCapacity();
    }
}

/// Return the result of `call` from an arm of its own for each variant. Returns
/// the local that holds its discriminant.
fn decide(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store, stmt: CFStmtId) Allocator.Error!LIR.LocalId {
    const call = store.getCFStmtImmediate(stmt).assign_call;
    const origin = store.stmtOrigin(call.next);
    const result = layouts.getLayout(store.getLocal(call.target).layout_idx);
    const variant_count = layouts.getTagUnionInfo(result).variants.len;
    const branches = try allocator.alloc(LIR.CFSwitchBranch, variant_count - 1);
    defer allocator.free(branches);
    for (branches, 0..) |*branch, variant| {
        branch.* = .{ .value = variant, .body = try store.addCFStmt(.{ .ret = .{ .value = call.target } }, origin) };
    }
    const discriminant = try store.addLocal(.{ .layout_idx = .u32 });
    const decision = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = discriminant,
        .branches = try store.addCFSwitchBranches(branches),
        .default_branch = call.next,
    } }, origin);
    store.getCFStmtPtr(stmt).assign_call.next = try store.addCFStmt(.{ .assign_ref = .{
        .target = discriminant,
        .op = .discriminant(call.target),
        .next = decision,
    } }, origin);
    return discriminant;
}

/// The direct calls reachable from the calls in question, by procedures
/// numbered in the order they were reached.
const CallGraph = struct {
    numbers: collections.DenseMap(LIR.LirProcSpecId, u32),
    /// The strongly connected component of each procedure.
    component: []const u32,
    /// The procedures that may return with an erased call left to make.
    leaves_call: []const bool,

    const Edge = struct { caller: u32, callee: u32, returned: bool };

    fn init(arena: Allocator, store: *const LirStore, calls: []const Call) Allocator.Error!CallGraph {
        var numbers = collections.DenseMap(LIR.LirProcSpecId, u32).init(arena);
        var procs = std.ArrayList(LIR.LirProcSpecId).empty;
        var edges = std.ArrayList(Edge).empty;
        var leaves_call = std.ArrayList(bool).empty;
        for (calls) |call| _ = try number(arena, &numbers, &procs, call.proc);
        var next: u32 = 0;
        while (next < procs.items.len) : (next += 1) {
            try leaves_call.append(arena, false);
            const proc = store.getProcSpecImmediate(procs.items[next]);
            const body = proc.body.get() orelse continue;
            const joins = store.getJoinPointSpan(proc.join_points);
            var walk = try BodyClone.ReachableStmts.initWithAllocator(store, body, arena);
            for (0..joins.len) |index| try walk.work.append(walk.allocator, GuardedList.at(joins, index).body);
            while (try walk.next()) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                switch (stmt.*) {
                    .assign_call => |call| try edges.append(arena, .{
                        .caller = next,
                        .callee = try number(arena, &numbers, &procs, call.proc),
                        .returned = returns(store, proc.join_points, call.target, call.next),
                    }),
                    .assign_call_erased => |call| if (returns(store, proc.join_points, call.target, call.next)) {
                        leaves_call.items[next] = true;
                    },
                    .dyn => |dyn| if (store.stmtRow(dyn.data) == .call_erased and
                        (dyn.target == null or returns(store, proc.join_points, dyn.target.?, dyn.next)))
                    {
                        leaves_call.items[next] = true;
                    },
                    .init_uninitialized, .assign_ref, .assign_literal, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .set_local, .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => {},
                }
            }
        }
        var spread = true;
        while (spread) {
            spread = false;
            for (edges.items) |edge| {
                if (!edge.returned or !leaves_call.items[edge.callee] or leaves_call.items[edge.caller]) continue;
                leaves_call.items[edge.caller] = true;
                spread = true;
            }
        }
        const starts = try arena.alloc(u32, procs.items.len + 1);
        @memset(starts, 0);
        for (edges.items) |edge| starts[edge.caller + 1] += 1;
        for (starts[1..], 0..) |*start, index| start.* += starts[index];
        const callees = try arena.alloc(u32, edges.items.len);
        // The walk above visits one caller after another, so the edges are
        // already in row order.
        for (edges.items, callees) |edge, *callee| callee.* = edge.callee;
        const callers = try collections.csr.transpose(arena, starts, callees);
        const components = try collections.scc.compute(arena, starts, callees, callers.starts, callers.targets);
        return .{ .numbers = numbers, .component = components.component_of, .leaves_call = leaves_call.items };
    }

    fn number(arena: Allocator, numbers: *collections.DenseMap(LIR.LirProcSpecId, u32), procs: *std.ArrayList(LIR.LirProcSpecId), proc: LIR.LirProcSpecId) Allocator.Error!u32 {
        const entry = try numbers.getOrPut(proc);
        if (!entry.found_existing) {
            entry.value_ptr.* = @intCast(procs.items.len);
            try procs.append(arena, proc);
        }
        return entry.value_ptr.*;
    }

    /// Whether nothing depends on `call` giving up its caller's frame.
    fn keepsFrame(self: *const CallGraph, store: *const LirStore, call: Call) bool {
        const caller = self.numbers.get(call.proc).?;
        const callee = self.numbers.get(store.getCFStmtImmediate(call.stmt).assign_call.proc).?;
        return self.component[caller] != self.component[callee] and !self.leaves_call[callee];
    }

    /// Whether the procedure returns `result` from `next` on, past copies of it
    /// and jumps.
    fn returns(store: *const LirStore, joins: LIR.JoinPointSpan, result: LIR.LocalId, next: CFStmtId) bool {
        var value = result;
        var cursor = next;
        while (true) {
            const stmt = store.getCFStmtImmediate(cursor);
            if (stmt.* == .ret) return stmt.ret.value == value;
            if (stmt.* == .jump) {
                const points = store.getJoinPointSpan(joins);
                cursor = for (0..points.len) |index| {
                    const point = GuardedList.at(points, index);
                    if (point.id == stmt.jump.target) break point.body;
                } else return false;
                // Only a return of the value or another jump is followed on, so
                // a loop ends the walk at its first other statement.
                if (store.getCFStmtImmediate(cursor).* != .ret) return false;
                continue;
            }
            if (BodyClone.copiedLocal(stmt.*) != value) return false;
            value = BodyClone.writtenLocal(stmt.*).?;
            cursor = BodyClone.linearNextOrNull(stmt.*).?;
        }
    }
};
