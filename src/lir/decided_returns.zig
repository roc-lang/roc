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
    const read = try store.addCFStmt(.{ .assign_ref = .{
        .target = discriminant,
        .op = .discriminant(call.target),
        .next = decision,
    } }, origin);
    store.getCFStmtPtr(stmt).assign_call.next = read;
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
        // The body of each join of the procedure at hand.
        var joins = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(arena);
        var next: u32 = 0;
        while (next < procs.items.len) : (next += 1) {
            try leaves_call.append(arena, false);
            const proc = store.getProcSpecImmediate(procs.items[next]);
            const body = proc.body.get() orelse continue;
            // A join encloses every jump to it, so the walk comes to it first.
            joins.clearRetainingCapacity();
            var walk = try BodyClone.ReachableStmts.initWithAllocator(store, body, arena);
            while (try walk.next()) |stmt_id| {
                const stmt = store.getCFStmtImmediate(stmt_id);
                switch (stmt.*) {
                    .assign_call => |call| try edges.append(arena, .{
                        .caller = next,
                        .callee = try number(arena, &numbers, &procs, call.proc),
                        .returned = returns(store, &joins, call.target, call.next),
                    }),
                    .assign_call_erased => |call| if (returns(store, &joins, call.target, call.next)) {
                        leaves_call.items[next] = true;
                    },
                    .dyn => |dyn| if (store.stmtRow(dyn.data) == .call_erased and
                        (dyn.target == null or returns(store, &joins, dyn.target.?, dyn.next)))
                    {
                        leaves_call.items[next] = true;
                    },
                    .join => |join| try joins.put(join.id, join.body),
                    .init_uninitialized, .assign_ref, .assign_literal, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .set_local, .store_struct, .store_tag, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .jump, .ret, .crash => {},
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
    fn returns(store: *const LirStore, joins: *const collections.DenseMap(LIR.JoinPointId, CFStmtId), result: LIR.LocalId, next: CFStmtId) bool {
        var value = result;
        var cursor = next;
        while (true) {
            const stmt = store.getCFStmtImmediate(cursor);
            if (stmt.* == .ret) return stmt.ret.value == value;
            if (stmt.* == .jump) {
                cursor = joins.get(stmt.jump.target).?;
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

const TestProgram = @import("test_program.zig");

const UnreadStores = @import("unread_stores.zig");

test "a returned call that changes part of a parameter is decided" {
    var program = try TestProgram.init();
    defer program.deinit();
    const change = try program.fallible(program.list);
    const pair = try program.record(&.{ program.list, program.list });
    const s = try program.local(pair);
    const fails = try program.local(.u64);
    const items = try program.local(program.list);
    const result = try program.local(change.result);
    const caller = try program.proc(&.{ s, fails }, try program.field(items, s, 0, try program.call(result, change.proc, &.{ items, fails }, try program.ret(result))), change.result);
    try UnreadStores.runTest(&program, &.{caller});
    // Both arms return the result as it is.
    for (try program.arms(program.bodyOf(caller))) |arm| {
        try std.testing.expectEqual(result, program.store.getCFStmt(arm).ret.value);
    }
}

test "a returned call beside a list only another path uses is decided" {
    var program = try TestProgram.init();
    defer program.deinit();
    // `if other change(b) else change({ a, b })`, whose callee never reads `b`
    // out of the record. The record is given nothing for it, so `b` is still
    // the caller's to hand back or release.
    const pair = try program.record(&.{ program.list, program.list });
    const change = try program.fallible(program.list);
    const change_pair = try program.fallible(pair);
    const a = try program.local(program.list);
    const b = try program.local(program.list);
    const other = try program.local(.u64);
    const made = try program.local(pair);
    const one = try program.local(change.result);
    const two = try program.local(change.result);
    const arm = try program.build(made, &.{ a, b }, try program.call(two, change_pair.proc, &.{ made, other }, try program.ret(two)));
    const caller = try program.proc(&.{ a, b, other }, try program.branch(other, try program.call(one, change.proc, &.{ b, other }, try program.ret(one)), arm), change.result);
    try UnreadStores.runTest(&program, &.{caller});
    const arms = try program.arms(program.bodyOf(caller));
    for (arms, [_]LIR.LocalId{ one, two }) |start, result| {
        const call = try program.first(start, .assign_call);
        for (try program.arms(program.store.getCFStmt(call).assign_call.next)) |returned| {
            try std.testing.expectEqual(result, program.store.getCFStmt(returned).ret.value);
        }
    }
}

test "a returned call given everything, or one that replaces its caller's frame, stays as it is" {
    var program = try TestProgram.init();
    defer program.deinit();
    const change = try program.fallible(program.list);
    const items = try program.local(program.list);
    const fails = try program.local(.u64);
    const result = try program.local(change.result);
    const forwards = try program.proc(&.{ items, fails }, try program.call(result, change.proc, &.{ items, fails }, try program.ret(result)), change.result);

    // `loop = |s, n| if n == 1 change(s.0) else loop({ a: s.0, b: s.1 }, n)`.
    const pair = try program.record(&.{ program.list, program.list });
    const s = try program.local(pair);
    const n = try program.local(.u64);
    const looping = try program.declare(&.{ s, n }, change.result);
    const first = try program.local(program.list);
    const again = try program.local(pair);
    const next = try program.local(change.result);
    const round = try program.field(first, s, 0, try program.build(again, &.{ first, first }, try program.call(next, looping, &.{ again, n }, try program.ret(next))));
    const last = try program.local(change.result);
    const taken = try program.local(program.list);
    const leave = try program.field(taken, s, 0, try program.call(last, change.proc, &.{ taken, n }, try program.ret(last)));
    try program.define(looping, try program.branch(n, leave, round));
    try UnreadStores.runTest(&program, &.{ forwards, looping });

    try std.testing.expectEqual(0, try program.count(forwards, .switch_stmt));
    const leaving, const repeating = try program.arms(program.bodyOf(looping));
    try std.testing.expectEqual(1, try program.countFrom(leaving, .switch_stmt));
    try std.testing.expectEqual(0, try program.countFrom(repeating, .switch_stmt));
}

test "a callee that leaves its caller a call through a join is seen whether or not the join is listed" {
    for ([_]bool{ false, true }) |is_listed| {
        var program = try TestProgram.init();
        defer program.deinit();
        // `callee = |items, make, n| if n == 1 make(n) else Ok(reverse(items))`,
        // which gives what `make` returns to a join that returns it.
        const outcome = try program.result(program.list);
        const items = try program.local(program.list);
        const make = try program.local(try program.layouts.insertErasedCallable());
        const n = try program.local(.u64);
        const made = try program.local(outcome);
        const out = try program.local(outcome);
        const reversed = try program.local(program.list);
        const done = try program.local(outcome);
        const calls_make = try program.add(.{ .assign_call_erased = .{
            .target = made,
            .data = try program.store.addStmtRow(LIR.ErasedCallData, .{
                .closure = make,
                .args = try program.store.addLocalSpan(&.{n}),
                .arg_plan = try program.store.internErasedCallArgsPlan(&program.layouts, &.{.u64}),
            }),
            .next = try program.set(out, made, try program.jump(0)),
        } });
        const changes = try program.lowLevel(reversed, .list_reverse, &.{items}, try program.tag(done, reversed, try program.ret(done)));
        const callee = try program.proc(&.{ items, make, n }, try program.join(0, &.{out}, try program.ret(out), try program.branch(n, calls_make, changes)), outcome);
        if (!is_listed) program.store.getProcSpecPtr(callee).join_points = .empty();

        // `|s, make, n| callee(s.0, make, n)`, whose frame that call replaces.
        const s = try program.local(try program.record(&.{ program.list, program.list }));
        const given = try program.local(try program.layouts.insertErasedCallable());
        const number = try program.local(.u64);
        const taken = try program.local(program.list);
        const result = try program.local(outcome);
        const caller = try program.proc(&.{ s, given, number }, try program.field(taken, s, 0, try program.call(result, callee, &.{ taken, given, number }, try program.ret(result))), outcome);
        try UnreadStores.runTest(&program, &.{ callee, caller });
        try std.testing.expectEqual(0, try program.count(caller, .switch_stmt));
    }
}
