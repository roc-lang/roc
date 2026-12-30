//! Removes join parameters that no statement reads.
//!
//! Lowering carries every `var` an `if` or `match` reassigns out of the
//! construct as a join parameter, whether or not anything reads the variable
//! afterwards. A parameter nothing reads is still written on every entry, and
//! that `set_local` is a use of the written value after everything that
//! precedes it on the entry path. When the entry path passes the same value to
//! a consuming call first, ARC must retain it for the call so the write still
//! has a value to store, and the call sees a shared value it must copy.
//!
//! This pass runs after direct LIR lowering and before ARC insertion. It finds
//! the values something needs, starting from the statements that have an
//! effect or decide control flow and following each needed value back through
//! the statements that define it. A join parameter qualifies when nothing
//! needs it and every statement writing it only computes a value: the
//! parameter is removed from its join, and each of its writes is deleted by
//! routing the write's incoming edges to the write's successor. A definition
//! that only computes a value nothing needs is deleted the same way, since a
//! dead alias is still a read ARC keeps its value alive for. A parameter that
//! only feeds its own next value, around a loop or through other such
//! parameters, is needed by nothing, so it goes too. A procedure without join
//! parameters is left unchanged.
//!
//! Deleting writes can leave a switch whose arms all do the same thing: jump
//! to one join. Such a switch decides nothing, so it is replaced by that
//! jump. Its condition may then be needed by nothing, so the pass repeats
//! after replacing a switch; otherwise one round deletes everything it can.
//!
//! A parameter is never removed when anything reads it outside an operand
//! position: a join's retained or maybe-uninitialized lists. A procedure
//! argument that is also a join parameter is defined by the call as well as by
//! its writes, so it is never removed either.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");
const PureTotal = @import("pure_total.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

const LocalSet = collections.DenseMap(LocalId, void);

/// One statement that only computes its target, chained to the previous such
/// statement with the same target.
const Compute = struct { stmt: CFStmtId, target: LocalId, next: CFStmtId, previous: collections.OptionalU32 };

/// Prune one procedure with task-local scratch; rewritten LIR stays in the store.
/// `guarded_reads` holds the static data slots whose reads can fail (see
/// `ProcPasses.runSegmentTimed`); a read of one is never deleted.
pub fn runProc(store: *LirStore, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator, guarded_reads: ?*const std.DynamicBitSetUnmanaged) Allocator.Error!void {
    var pass = Pass.init(store, proc_id, scratch_allocator, guarded_reads);
    defer pass.deinit();
    while (try pass.round()) {}
}

const Pass = struct {
    store: *LirStore,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
    /// Static data slots whose reads can fail.
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
    stmts: std.ArrayList(CFStmtId) = .empty,
    /// The `join` statements whose joins have parameters.
    joins: std.ArrayList(CFStmtId) = .empty,
    switches: std.ArrayList(CFStmtId) = .empty,
    /// Every statement that only computes its target.
    computes: std.ArrayList(Compute) = .empty,
    /// The last of each local's statements in `computes`.
    last_compute: collections.DenseMap(LocalId, u32),
    /// Locals something needs.
    needed: LocalSet,
    /// Needed locals whose defining statements are not followed yet.
    pending: std.ArrayList(LocalId) = .empty,
    /// Statements this round deletes, mapped to their successor.
    deleted: collections.DenseMap(CFStmtId, CFStmtId),

    fn init(store: *LirStore, proc_id: LIR.LirProcSpecId, allocator: Allocator, guarded_reads: ?*const std.DynamicBitSetUnmanaged) Pass {
        return .{
            .store = store,
            .proc_id = proc_id,
            .allocator = allocator,
            .guarded_reads = guarded_reads,
            .last_compute = collections.DenseMap(LocalId, u32).init(allocator),
            .needed = LocalSet.init(allocator),
            .deleted = collections.DenseMap(CFStmtId, CFStmtId).init(allocator),
        };
    }

    fn deinit(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.joins.deinit(self.allocator);
        self.switches.deinit(self.allocator);
        self.computes.deinit(self.allocator);
        self.last_compute.deinit();
        self.needed.deinit();
        self.pending.deinit(self.allocator);
        self.deleted.deinit();
    }

    /// Delete everything nothing needs, then replace each switch that leaves
    /// deciding nothing. Returns whether it replaced one, which may leave
    /// more that nothing needs.
    fn round(self: *Pass) Allocator.Error!bool {
        self.stmts.clearRetainingCapacity();
        self.joins.clearRetainingCapacity();
        self.switches.clearRetainingCapacity();
        self.computes.clearRetainingCapacity();
        self.last_compute.clearRetainingCapacity();
        self.needed.clearRetainingCapacity();
        self.pending.clearRetainingCapacity();
        self.deleted.clearRetainingCapacity();

        const store = self.store;
        const proc = store.getProcSpecImmediate(self.proc_id);
        const body = proc.body.get() orelse return false;

        try self.needSpan(proc.args);
        var walk = try BodyClone.ReachableStmts.initWithAllocator(store, body, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            try self.stmts.append(self.allocator, stmt_id);
            try self.noteStmt(stmt_id, store.getCFStmt(stmt_id));
        }
        if (self.joins.items.len == 0) return false;

        while (self.pending.pop()) |local| {
            var cursor = self.last_compute.get(local);
            while (cursor) |index| {
                const compute = self.computes.items[index];
                try BodyClone.tryForEachStmtRead(store, store.getCFStmt(compute.stmt), self, Pass.need);
                cursor = compute.previous.get();
            }
        }

        for (self.computes.items) |compute| {
            if (!self.needed.contains(compute.target)) try self.deleted.put(compute.stmt, compute.next);
        }
        for (self.joins.items) |join| try self.pruneJoinParams(join);

        // The walk reaches a switch before the switches inside its arms, so
        // the inner ones are replaced before the outer ones are looked at.
        var replaced_switch = false;
        var index = self.switches.items.len;
        while (index > 0) {
            index -= 1;
            const switch_id = self.switches.items[index];
            const next = self.onlyOutcome(switch_id) orelse continue;
            try self.deleted.put(switch_id, next);
            replaced_switch = true;
        }
        if (self.deleted.count() == 0) return false;

        for (self.stmts.items) |stmt_id| {
            if (self.deleted.contains(stmt_id)) continue;
            BodyClone.redirectSuccessors(store, stmt_id, self, resolve);
        }
        store.getProcSpecPtr(self.proc_id).body = .some(resolve(self, body));
        return replaced_switch;
    }

    /// Record a statement that only computes its target; any other statement
    /// needs what it reads, and keeps the locals it defines.
    fn noteStmt(self: *Pass, stmt_id: CFStmtId, stmt: LIR.CFStmt) Allocator.Error!void {
        if (self.computeNext(stmt)) |next| {
            const target = BodyClone.definedTarget(stmt).?;
            const last = try self.last_compute.getOrPut(target);
            try self.computes.append(self.allocator, .{
                .stmt = stmt_id,
                .target = target,
                .next = next,
                .previous = if (last.found_existing) .some(last.value_ptr.*) else .none,
            });
            last.value_ptr.* = @intCast(self.computes.items.len - 1);
            return;
        }
        const store = self.store;
        try BodyClone.tryForEachStmtRead(store, stmt, self, Pass.need);
        switch (stmt) {
            .join => |join| {
                if (join.params.len != 0) try self.joins.append(self.allocator, stmt_id);
                const extra = store.stmtRowOrDefault(join.extra);
                try self.needSpan(extra.retained);
                try self.needSpan(extra.maybe_uninitialized_params);
                try self.needSpan(extra.maybe_uninitialized_conditions);
                return;
            },
            .switch_stmt => try self.switches.append(self.allocator, stmt_id),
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
            .set_local,
            .dyn,
            .store_struct,
            .store_tag,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            => {},
        }
        try BodyClone.tryForEachStmtDef(store, stmt, self, Pass.need);
    }

    /// The successor of a statement that only computes its target from its
    /// operands, with no effect, failure, or divergence; null for any other
    /// statement. A read of a compile-time value whose evaluation can fail is
    /// a failure: the compile-time value guards turn it into a crash when the
    /// evaluation did fail.
    fn computeNext(self: *const Pass, stmt: LIR.CFStmt) ?CFStmtId {
        return switch (stmt) {
            .set_local => |assign| assign.next,
            .assign_ref => |assign| assign.next,
            .assign_literal => |assign| if (PureTotal.isPureTotalLiteral(assign.value, self.guarded_reads)) assign.next else null,
            .assign_list => |assign| assign.next,
            .assign_struct => |assign| assign.next,
            .assign_tag => |assign| assign.next,
            .assign_low_level => |assign| if (self.store.getLocal(assign.target).dyn == null and PureTotal.isPureTotalLowLevelStmt(self.store, assign)) assign.next else null,
            .init_uninitialized,
            .dyn,
            .join,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .store_struct,
            .store_tag,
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
            .switch_initialized_payload,
            .str_match,
            .str_match_set,
            .jump,
            .ret,
            .crash,
            => null,
        };
    }

    fn need(self: *Pass, local: LocalId) Allocator.Error!void {
        if ((try self.needed.getOrPut(local)).found_existing) return;
        try self.pending.append(self.allocator, local);
    }

    fn needSpan(self: *Pass, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |index| try self.need(GuardedList.at(locals, index));
    }

    /// What every arm of the switch does, when that is one statement they
    /// share or a jump to one join.
    fn onlyOutcome(self: *Pass, switch_id: CFStmtId) ?CFStmtId {
        const switch_stmt = self.store.getCFStmtImmediate(switch_id).switch_stmt;
        const outcome = self.resolve(switch_stmt.default_branch);
        const branches = self.store.getCFSwitchBranches(switch_stmt.branches);
        for (0..branches.len) |index| {
            const arm = self.resolve(GuardedList.at(branches, index).body);
            if (arm == outcome) continue;
            const arm_stmt = self.store.getCFStmtImmediate(arm);
            const outcome_stmt = self.store.getCFStmtImmediate(outcome);
            if (arm_stmt.* != .jump or outcome_stmt.* != .jump) return null;
            if (arm_stmt.jump.target != outcome_stmt.jump.target) return null;
        }
        return outcome;
    }

    fn pruneJoinParams(self: *Pass, join_stmt: CFStmtId) Allocator.Error!void {
        var kept = std.ArrayList(LocalId).empty;
        defer kept.deinit(self.allocator);
        const params = self.store.getLocalSpan(self.store.getCFStmtImmediate(join_stmt).join.params);
        for (0..params.len) |index| {
            const param = GuardedList.at(params, index);
            if (self.needed.contains(param)) try kept.append(self.allocator, param);
        }
        if (kept.items.len == params.len) return;
        const kept_span = try self.store.addLocalSpan(kept.items);
        self.store.getCFStmtPtr(join_stmt).join.params = kept_span;
    }

    /// The first statement at or after `id` that this round keeps. Deleted
    /// statements each move strictly forward, so a run of them ends at a kept
    /// statement.
    fn resolve(self: *Pass, id: CFStmtId) CFStmtId {
        var current = id;
        while (self.deleted.get(current)) |next| current = next;
        return current;
    }
};

test {
    std.testing.refAllDecls(@This());
}
