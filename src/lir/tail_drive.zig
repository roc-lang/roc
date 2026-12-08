//! Decide where pending erased calls are run.
//!
//! ARC leaves an erased call in tail position `deferred`: instead of making
//! the call, its procedure records it as pending and returns, so the frame is
//! gone before the callee runs. Something must then make that call. This pass
//! finds every statement after which a call can be pending and states, on the
//! statement itself, whether the pending calls are run there.
//!
//! A procedure may hand a pending call up to its caller only when that caller
//! is known to deal with it. A direct call from Roc code is such a caller,
//! because this pass sees it. The erased-call runtime is one too, and an
//! erased-callable procedure learns at entry whether that is who called it.
//! Anything else, such as a host calling a root, or a procedure whose address
//! is taken, is not, so those procedures run their own pending calls.
//!
//! A statement hands its pending call up when nothing but reference-count
//! statements, ARC's residual-release projections, and jumps into a join body
//! separates it from the return of its result. Those statements are safe to
//! run before the pending call: a pending call owns its closure and every
//! argument, and the cleanup projections do not read or overwrite its result.

const std = @import("std");
const builtin = @import("builtin");
const collections = @import("collections");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");
const invariant = @import("base").invariant;

const LIR = core.LIR;
const LirStore = core.LirStore;
const Allocator = std.mem.Allocator;

const DirectCall = struct {
    caller: u32,
    callee: u32,
    stmt: LIR.CFStmtId,
    /// How this call's value reaches the caller's return, if it does.
    returns: Returns,
};

const Returns = enum {
    /// Something other than returning it reads the value.
    no,
    /// Nothing but reference-count statements, residual-release projections,
    /// and jumps into a join body separates the call from its value's return.
    unchanged,
};

const DeferredCall = struct {
    caller: u32,
    stmt: LIR.CFStmtId,
    /// How the deferred call's value reaches the caller's return.
    returns: Returns,
};

/// Stamp `drive` on every statement that can be followed by a pending call.
/// `entered_from_outside` names the procedures something other than a direct
/// Roc call or the erased-call runtime can enter. `deferred_erased_calls` is
/// ARC's report of whether its insertion deferred any erased call
/// (`Arc.InsertResult`); no other stage produces a deferred call.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    entered_from_outside: []const []const LIR.LirProcSpecId,
    deferred_erased_calls: bool,
) Allocator.Error!void {
    const proc_count = store.procSpecCount();
    // Only a deferred call or a cached body's summary can seed a pending
    // call. Without either, no procedure may leave one and no statement is
    // stamped, so the walk is skipped and only the summaries are committed.
    if (!deferred_erased_calls and !anyExternalMayLeavePending(store)) {
        if (builtin.mode == .debug) {
            var walk = try Walk.collect(allocator, store, entered_from_outside);
            defer walk.deinit(allocator);
            if (walk.deferred_calls.items.len != 0) {
                invariant("tail drive found a deferred erased call ARC did not report", .{});
            }
            var may_pend = try walk.mayPend(allocator, store);
            defer may_pend.deinit(allocator);
            if (may_pend.count() != 0) invariant("tail drive found a pending call without a deferred call or cached summary", .{});
        }
        for (0..proc_count) |index| {
            store.getProcSpecPtr(@fromBackingInt(@as(u32, @intCast(index)))).may_leave_pending = false;
        }
        return;
    }

    var walk = try Walk.collect(allocator, store, entered_from_outside);
    defer walk.deinit(allocator);
    const direct_calls = &walk.direct_calls;
    const deferred_calls = &walk.deferred_calls;
    const outside = &walk.outside;
    var may_pend = try walk.mayPend(allocator, store);
    defer may_pend.deinit(allocator);

    for (0..proc_count) |index| {
        store.getProcSpecPtr(@fromBackingInt(@as(u32, @intCast(index)))).may_leave_pending = may_pend.isSet(index);
    }

    for (deferred_calls.items) |deferred| {
        const drive = driveAfter(store, outside, deferred.caller, deferred.returns != .no);
        switch (store.getCFStmtPtr(deferred.stmt).*) {
            .assign_call_erased => |*updated| {
                var data = store.stmtRow(updated.data);
                data.drive = drive;
                updated.data = try store.addStmtRow(LIR.ErasedCallData, data);
            },
            .dyn => |*updated| {
                var op = store.stmtRow(updated.data);
                op.call_erased.drive = drive;
                updated.data = try store.addStmtRow(LIR.DynOp, op);
            },
            .init_uninitialized, .assign_ref, .assign_literal, .assign_call, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .arena_enter, .arena_exit, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => unreachable, // only erased calls are collected as deferred
        }
        const caller = store.getProcSpecPtr(@fromBackingInt(deferred.caller));
        caller.uses_pending_cell = true;
        if (drive == .unless_caller_drives) caller.reads_caller_drives = true;
    }
    for (direct_calls.items) |call| {
        if (!may_pend.isSet(call.callee)) continue;
        const drive = driveAfter(store, outside, call.caller, call.returns != .no);
        const updated = &store.getCFStmtPtr(call.stmt).assign_call;
        var extra = store.stmtRowOrDefault(updated.extra);
        extra.drive = drive;
        // A call that runs pending calls afterwards keeps its frame to do so.
        if (drive.canDriveHere()) extra.frame_call = .ordinary;
        updated.extra = try store.addOptionalStmtRow(LIR.CallExtra, extra);
        const caller = store.getProcSpecPtr(@fromBackingInt(call.caller));
        caller.uses_pending_cell = true;
        if (drive == .unless_caller_drives) caller.reads_caller_drives = true;
    }
}

/// Whether a body-less procedure the native cache supplied may return with a
/// call pending, by the summary its producer committed.
fn anyExternalMayLeavePending(store: *const LirStore) bool {
    for (0..store.procSpecCount()) |index| {
        const proc = store.getProcSpecImmediate(@fromBackingInt(@as(u32, @intCast(index))));
        if (proc.external and proc.may_leave_pending) return true;
    }
    return false;
}

/// Every direct call and deferred call reachable from a procedure body, and
/// the procedures something other than Roc code or the erased-call runtime
/// can enter.
const Walk = struct {
    direct_calls: std.ArrayList(DirectCall),
    deferred_calls: std.ArrayList(DeferredCall),
    outside: std.bit_set.DynamicBitSetUnmanaged,

    fn deinit(self: *Walk, allocator: Allocator) void {
        self.direct_calls.deinit(allocator);
        self.deferred_calls.deinit(allocator);
        self.outside.deinit(allocator);
    }

    fn collect(
        allocator: Allocator,
        store: *const LirStore,
        entered_from_outside: []const []const LIR.LirProcSpecId,
    ) Allocator.Error!Walk {
        const proc_count = store.procSpecCount();
        var walk: Walk = .{
            .direct_calls = .empty,
            .deferred_calls = .empty,
            .outside = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, proc_count),
        };
        errdefer walk.deinit(allocator);
        for (entered_from_outside) |procs| {
            for (procs) |proc| walk.outside.set(@backingInt(proc));
        }

        var seen = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, store.cfStmtCount());
        defer seen.deinit(allocator);
        var work = std.ArrayList(LIR.CFStmtId).empty;
        defer work.deinit(allocator);
        // The body of each join of the procedure being walked, by join id. A
        // join encloses every jump to it, so it is recorded before they are
        // read. Join ids can be unique across the whole store, so the table
        // is never shrunk: each procedure clears only the entries it set, and
        // reads see the prefix up to its largest join id.
        var join_bodies = std.ArrayList(collections.OptionalId(LIR.CFStmtId)).empty;
        defer join_bodies.deinit(allocator);
        var touched_joins = std.ArrayList(u32).empty;
        defer touched_joins.deinit(allocator);
        var join_len: usize = 0;
        for (0..proc_count) |proc_index| {
            const proc = store.getProcSpecImmediate(@fromBackingInt(@as(u32, @intCast(proc_index))));
            const body = proc.body.get() orelse continue;
            for (touched_joins.items) |join_index| join_bodies.items[join_index] = .none;
            touched_joins.clearRetainingCapacity();
            join_len = 0;
            try work.append(allocator, body);
            while (work.pop()) |stmt_id| {
                if (seen.isSet(@backingInt(stmt_id))) continue;
                seen.set(@backingInt(stmt_id));
                const stmt = store.getCFStmt(stmt_id);
                if (stmt == .join) {
                    const join_index = @backingInt(stmt.join.id);
                    if (join_index >= join_bodies.items.len) {
                        try join_bodies.appendNTimes(allocator, .none, join_index + 1 - join_bodies.items.len);
                    }
                    try touched_joins.append(allocator, join_index);
                    join_bodies.items[join_index] = .some(stmt.join.body);
                    join_len = @max(join_len, join_index + 1);
                } else if (stmt == .assign_call) {
                    try walk.direct_calls.append(allocator, .{
                        .caller = @intCast(proc_index),
                        .callee = @backingInt(stmt.assign_call.proc),
                        .stmt = stmt_id,
                        .returns = returnOf(store, join_bodies.items[0..join_len], stmt.assign_call.target, stmt.assign_call.next),
                    });
                } else if (stmt == .assign_call_erased) {
                    const erased = store.stmtRow(stmt.assign_call_erased.data);
                    if (erased.deferred) try walk.deferred_calls.append(allocator, .{
                        .caller = @intCast(proc_index),
                        .stmt = stmt_id,
                        .returns = returnOf(store, join_bodies.items[0..join_len], stmt.assign_call_erased.target, stmt.assign_call_erased.next),
                    });
                } else if (stmt == .dyn) {
                    const op = store.stmtRow(stmt.dyn.data);
                    if (op == .call_erased and op.call_erased.deferred) try walk.deferred_calls.append(allocator, .{
                        .caller = @intCast(proc_index),
                        .stmt = stmt_id,
                        .returns = returnOf(store, join_bodies.items[0..join_len], stmt.dyn.target.?, stmt.dyn.next),
                    });
                } else if (stmt == .assign_literal and stmt.assign_literal.value == .proc_ref) {
                    walk.outside.set(@backingInt(stmt.assign_literal.value.proc_ref));
                }
                try body_clone.appendSuccessors(store, &work, stmt_id, allocator);
            }
        }
        return walk;
    }

    /// The procedures that can return with a call pending: those that defer
    /// one themselves, or hand up one a callee left.
    fn mayPend(self: *const Walk, allocator: Allocator, store: *const LirStore) Allocator.Error!std.bit_set.DynamicBitSetUnmanaged {
        const proc_count = store.procSpecCount();
        var may_pend = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, proc_count);
        errdefer may_pend.deinit(allocator);
        // A body supplied by the native cache has already been analyzed by
        // its producer. Its absence here says nothing about whether it leaves
        // work pending; replay that explicit summary before propagating to
        // callers.
        for (0..proc_count) |index| {
            const proc = store.getProcSpecImmediate(@fromBackingInt(@as(u32, @intCast(index))));
            if (proc.external and proc.may_leave_pending) may_pend.set(index);
        }
        for (self.deferred_calls.items) |deferred| {
            if (deferred.returns == .no) continue;
            if (handsUp(store, &self.outside, deferred.caller) != .never) may_pend.set(deferred.caller);
        }
        // A caller hands up what its callee leaves pending when it returns
        // the call's value unchanged. Propagate from each procedure that may
        // pend to the callers of it that hand up, each procedure once.
        const first_caller = try allocator.alloc(collections.OptionalU32, proc_count);
        defer allocator.free(first_caller);
        @memset(first_caller, .none);
        const next_caller = try allocator.alloc(collections.OptionalU32, self.direct_calls.items.len);
        defer allocator.free(next_caller);
        for (self.direct_calls.items, 0..) |call, index| {
            if (call.returns == .no) continue;
            next_caller[index] = first_caller[call.callee];
            first_caller[call.callee] = .some(@intCast(index));
        }
        var pending = std.ArrayList(u32).empty;
        defer pending.deinit(allocator);
        var pending_iter = may_pend.iterator(.{});
        while (pending_iter.next()) |index| try pending.append(allocator, @intCast(index));
        while (pending.pop()) |callee| {
            var next_call = first_caller[callee].get();
            while (next_call) |call_index| : (next_call = next_caller[call_index].get()) {
                const caller = self.direct_calls.items[call_index].caller;
                if (may_pend.isSet(caller)) continue;
                if (handsUp(store, &self.outside, caller) == .never) continue;
                may_pend.set(caller);
                try pending.append(allocator, caller);
            }
        }
        return may_pend;
    }
};

const HandsUp = enum { never, always, when_runtime_called };

/// Whether a procedure may return with a call pending.
fn handsUp(store: *const LirStore, outside: *const std.bit_set.DynamicBitSetUnmanaged, proc_index: u32) HandsUp {
    const proc = store.getProcSpecImmediate(@fromBackingInt(proc_index));
    return switch (proc.abi) {
        .erased_callable, .erased_record => .when_runtime_called,
        .roc => if (outside.isSet(proc_index)) .never else .always,
    };
}

fn driveAfter(
    store: *const LirStore,
    outside: *const std.bit_set.DynamicBitSetUnmanaged,
    proc_index: u32,
    returns_unchanged: bool,
) LIR.PendingDrive {
    if (!returns_unchanged) return .always;
    return switch (handsUp(store, outside, proc_index)) {
        .never => .always,
        .always => .handed_up,
        .when_runtime_called => .unless_caller_drives,
    };
}

/// How the procedure returns `value` after `start`. Reference counts read no
/// value the pending call needs, since the call owns its closure and every
/// argument.
fn returnOf(
    store: *const LirStore,
    join_bodies: []const collections.OptionalId(LIR.CFStmtId),
    value: LIR.LocalId,
    call_next: LIR.CFStmtId,
) Returns {
    var current: LIR.CFStmtId = call_next;
    // Each jump enters a join body, and a body that jumps back to its own
    // join never returns, so more jumps than joins is such a cycle.
    var jumps: usize = 0;
    while (true) {
        const stmt = store.getCFStmtImmediate(current);
        switch (stmt.*) {
            .ret => |ret| return if (ret.value == value) .unchanged else .no,
            .jump => |jump| {
                const join_index = @backingInt(jump.target);
                if (jumps == join_bodies.len or join_index >= join_bodies.len) return .no;
                jumps += 1;
                current = join_bodies[join_index].get() orelse return .no;
            },
            .incref => |rc| current = rc.next,
            .decref => |rc| current = rc.next,
            .decref_if_initialized => |rc| current = rc.next,
            .free => |rc| current = rc.next,
            .assign_ref => |assign| {
                // Releasing a partially consumed aggregate projects its
                // remaining fields before decrefing them. ARC already states
                // that purpose; these reads need no completed call result.
                const origin = store.stmtOrigin(current).kind;
                if (origin != .arc_dismantle or
                    origin.arc_dismantle.subject_local == value or
                    assign.op.source == value or assign.target == value) return .no;
                current = assign.next;
            },
            .init_uninitialized, .assign_literal, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .debug, .expect, .expect_err, .dyn, .runtime_error, .comptime_exhaustiveness_failed, .arena_enter, .arena_exit, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .crash => return .no,
        }
    }
}

test "tail drive permits residual-release projections independent of the pending result" {
    const a = std.testing.allocator;
    const Case = enum { cleanup, unmarked, reads_result, overwrites_result, dismantles_result };
    for (std.enums.values(Case)) |case| {
        var store = LirStore.init(a);
        defer store.deinit();
        var layouts = try @import("layout").Store.init(a, .u64);
        defer layouts.deinit();
        const aggregate_layout = try layouts.putStructFields(&.{.{ .index = 0, .layout = .str }});
        const result = try store.addLocal(.{ .layout_idx = if (case == .reads_result) aggregate_layout else .str });
        const aggregate = try store.addLocal(.{ .layout_idx = aggregate_layout });
        const field = try store.addLocal(.{ .layout_idx = .str });
        const ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const release = try store.addCFStmt(.{ .decref = .{
            .value = field,
            .rc = try store.addRcHelperRef(.{ .concrete = .{ .op = .decref, .layout_idx = .str } }),
            .next = ret,
        } }, .test_fixture);
        var origin: LIR.StmtOrigin = .test_fixture;
        if (case != .unmarked) origin.kind = .{ .arc_dismantle = .{
            .subject_local = if (case == .dismantles_result) result else aggregate,
        } };
        const projection = try store.addCFStmt(.{ .assign_ref = .{
            .target = if (case == .overwrites_result) result else field,
            .op = .field(if (case == .reads_result) result else aggregate, 0),
            .next = release,
        } }, origin);
        try std.testing.expectEqual(
            if (case == .cleanup) Returns.unchanged else .no,
            returnOf(&store, &.{}, result, projection),
        );
    }
}

test "tail drive declarations are referenced" {
    std.testing.refAllDecls(@This());
}

test "cached pending-call summaries propagate without a locally deferred call" {
    const a = std.testing.allocator;
    for ([_]bool{ false, true }) |pending| {
        var store = LirStore.init(a);
        defer store.deinit();
        const external = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(1),
            .args = .empty(),
            .ret_layout = .u64,
            .external = true,
            .may_leave_pending = pending,
        }, .none);
        const value = try store.addLocal(.{ .layout_idx = .u64 });
        const ret = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
        const call = try store.addCFStmt(.{ .assign_call = .{
            .target = value,
            .proc = external,
            .args = .empty(),
            .next = ret,
        } }, .test_fixture);
        const relay = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(2),
            .args = .empty(),
            .body = .some(call),
            .ret_layout = .u64,
        }, .none);
        const result = try store.addLocal(.{ .layout_idx = .u64 });
        const root_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
        const root_call = try store.addCFStmt(.{ .assign_call = .{
            .target = result,
            .proc = relay,
            .args = .empty(),
            .next = root_ret,
        } }, .test_fixture);
        const root = try store.addProcSpec(.{
            .name = store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(3),
            .args = .empty(),
            .body = .some(root_call),
            .ret_layout = .u64,
        }, .none);
        try run(a, &store, &.{&.{root}}, false);
        try std.testing.expectEqual(pending, store.getProcSpecImmediate(external).may_leave_pending);
        try std.testing.expectEqual(pending, store.getProcSpecImmediate(relay).may_leave_pending);
        try std.testing.expect(!store.getProcSpecImmediate(root).may_leave_pending);
        // A relay passes its caller's cell on; a root waits with its own.
        try std.testing.expectEqual(pending, store.getProcSpecImmediate(external).takesPendingCell());
        try std.testing.expectEqual(pending, store.getProcSpecImmediate(relay).takesPendingCell());
        try std.testing.expectEqual(pending, store.getProcSpecImmediate(relay).uses_pending_cell);
        try std.testing.expect(!store.getProcSpecImmediate(root).takesPendingCell());
        try std.testing.expectEqual(pending, store.getProcSpecImmediate(root).uses_pending_cell);
        try std.testing.expectEqual(if (pending) LIR.PendingDrive.handed_up else .none, store.stmtRowOrDefault(store.getCFStmtImmediate(call).assign_call.extra).drive);
        try std.testing.expectEqual(if (pending) LIR.PendingDrive.always else .none, store.stmtRowOrDefault(store.getCFStmtImmediate(root_call).assign_call.extra).drive);
    }
}

test "without a deferred call or cached summary no procedure may leave a call pending" {
    const a = std.testing.allocator;
    var store = LirStore.init(a);
    defer store.deinit();
    const value = try store.addLocal(.{ .layout_idx = .u64 });
    const ret = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = .empty(),
        .body = .some(ret),
        .ret_layout = .u64,
        .may_leave_pending = true,
    }, .none);
    try run(a, &store, &.{&.{proc}}, false);
    try std.testing.expect(!store.getProcSpecImmediate(proc).may_leave_pending);
    try std.testing.expect(!store.getProcSpecImmediate(proc).uses_pending_cell);
}
