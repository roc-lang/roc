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
//! A switch whose arms only compute values and then all go on to one
//! statement, or all jump to one join, affects nothing but those values. Its
//! condition is needed only when a value one of its arms computes is, so a
//! parameter that only decides its own next value goes along with the switch
//! that decides it. The switch is replaced by what its arms go on to.
//!
//! A parameter is never removed when anything reads it outside an operand
//! position: a join's retained or maybe-uninitialized lists. A procedure
//! argument that is also a join parameter is defined by the call as well as by
//! its writes, so it is never removed either.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");
const KnownTagJump = @import("known_tag_jump.zig");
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
const Compute = struct {
    stmt: CFStmtId,
    target: LocalId,
    next: CFStmtId,
    previous: collections.OptionalU32,
    /// The innermost of `decisions` this statement is in an arm of, unless
    /// something other than a computing statement keeps that switch anyway.
    decision: collections.OptionalU32 = .none,
};

/// One `switch_stmt`.
const Decision = struct {
    stmt: CFStmtId,
    /// What every arm goes on to after only computing values.
    outcome: ?Outcome = null,
    /// The innermost switch this one is in an arm of, like
    /// `Compute.decision`.
    decision: collections.OptionalU32 = .none,
    needed: bool = false,
};

/// Where some of a switch's arms have got to.
const Outcome = struct {
    stmt: CFStmtId,
    /// The edges into `stmt` they arrive by.
    edges: u32,
    /// How many arms they are.
    arms: u32,
};

/// What the walk found out about a statement.
const Reached = struct {
    /// The edges into it.
    edges: u32 = 1,
    /// Its index in `ends`, if `ends` has it there.
    end: u32 = 0,
    role: union(enum) {
        /// Something other than what is needed keeps it.
        kept,
        /// Its index in `computes`.
        compute: u32,
        /// Its index in `decisions`.
        decision: u32,
    } = .kept,
};

/// Prune one procedure with task-local scratch; rewritten LIR stays in the store.
/// `guarded_reads` holds the static data slots whose reads can fail (see
/// `ProcPasses.runSegmentTimed`); a read of one is never deleted. Returns
/// whether a switch that stays decides on a tag some statement names, which
/// known-tag jumps and loop splitting both need to change anything.
pub fn runProc(store: *LirStore, proc_id: LIR.LirProcSpecId, scratch_allocator: Allocator, guarded_reads: ?*const std.DynamicBitSetUnmanaged) Allocator.Error!bool {
    var pass = Pass.init(store, proc_id, scratch_allocator, guarded_reads);
    defer pass.deinit();
    if (!try pass.markNeeded()) return false;
    try pass.deleteUnneeded();
    return pass.testsNamedTag();
}

const Pass = struct {
    store: *LirStore,
    proc_id: LIR.LirProcSpecId,
    allocator: Allocator,
    /// Static data slots whose reads can fail.
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
    stmts: std.ArrayList(CFStmtId) = .empty,
    reached: collections.DenseMap(CFStmtId, Reached),
    /// The `join` statements whose joins have parameters.
    joins: std.ArrayList(CFStmtId) = .empty,
    /// Every switch, each before the ones inside its arms.
    decisions: std.ArrayList(Decision) = .empty,
    /// Where the arms of the switch `findOutcome` is at stop.
    ends: std.ArrayList(Outcome) = .empty,
    /// Every statement that only computes its target.
    computes: std.ArrayList(Compute) = .empty,
    /// The last of each local's statements in `computes`.
    last_compute: collections.DenseMap(LocalId, u32),
    /// Locals something needs.
    needed: LocalSet,
    /// Needed locals whose defining statements are not followed yet.
    pending: std.ArrayList(LocalId) = .empty,
    /// Statements to delete, mapped to what replaces them.
    deleted: collections.DenseMap(CFStmtId, CFStmtId),

    fn init(store: *LirStore, proc_id: LIR.LirProcSpecId, allocator: Allocator, guarded_reads: ?*const std.DynamicBitSetUnmanaged) Pass {
        return .{
            .store = store,
            .proc_id = proc_id,
            .allocator = allocator,
            .guarded_reads = guarded_reads,
            .reached = collections.DenseMap(CFStmtId, Reached).init(allocator),
            .last_compute = collections.DenseMap(LocalId, u32).init(allocator),
            .needed = LocalSet.init(allocator),
            .deleted = collections.DenseMap(CFStmtId, CFStmtId).init(allocator),
        };
    }

    fn deinit(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.reached.deinit();
        self.joins.deinit(self.allocator);
        self.decisions.deinit(self.allocator);
        self.ends.deinit(self.allocator);
        self.computes.deinit(self.allocator);
        self.last_compute.deinit();
        self.needed.deinit();
        self.pending.deinit(self.allocator);
        self.deleted.deinit();
    }

    /// Find everything something needs. Returns false for a procedure without
    /// join parameters.
    fn markNeeded(self: *Pass) Allocator.Error!bool {
        const store = self.store;
        const proc = store.getProcSpecImmediate(self.proc_id);
        const body = proc.body.get() orelse return false;

        try self.needSpan(proc.args);
        try self.walk(body);
        if (self.joins.items.len == 0) return false;

        // A switch comes after the ones whose arms it is in, so going
        // backwards decides the inner ones first.
        var index = self.decisions.items.len;
        while (index > 0) {
            index -= 1;
            try self.findOutcome(@intCast(index));
        }

        while (self.pending.pop()) |local| {
            var cursor = self.last_compute.get(local);
            while (cursor) |compute_index| {
                const compute = self.computes.items[compute_index];
                try BodyClone.tryForEachStmtRead(store, store.getCFStmt(compute.stmt), self, Pass.need);
                try self.needDecision(compute.decision);
                cursor = compute.previous.get();
            }
        }
        return true;
    }

    fn deleteUnneeded(self: *Pass) Allocator.Error!void {
        const store = self.store;
        for (self.computes.items) |compute| {
            if (!self.needed.contains(compute.target)) try self.deleted.put(compute.stmt, compute.next);
        }
        for (self.decisions.items) |decision| {
            if (!decision.needed) try self.deleted.put(decision.stmt, decision.outcome.?.stmt);
        }
        for (self.joins.items) |join| try self.pruneJoinParams(join);
        if (self.deleted.count() == 0) return;

        for (self.stmts.items) |stmt_id| {
            if (self.deleted.contains(stmt_id)) continue;
            BodyClone.redirectSuccessors(store, stmt_id, self, resolve);
        }
        const proc = store.getProcSpecPtr(self.proc_id);
        proc.body = .some(resolve(self, proc.body.get().?));
    }

    /// Whether a needed switch's condition can hold a tag some statement
    /// names, following the statements that define it through copies and
    /// reads of a tag's discriminant. The statements deleting left out define
    /// only locals nothing needs, so none of them is on the way.
    fn testsNamedTag(self: *Pass) Allocator.Error!bool {
        var seen = LocalSet.init(self.allocator);
        defer seen.deinit();
        self.pending.clearRetainingCapacity();
        for (self.decisions.items) |decision| {
            if (decision.needed) try self.pending.append(self.allocator, self.store.getCFStmtImmediate(decision.stmt).switch_stmt.cond);
        }
        while (self.pending.pop()) |local| {
            if ((try seen.getOrPut(local)).found_existing) continue;
            var cursor = self.last_compute.get(local);
            while (cursor) |index| {
                const compute = self.computes.items[index];
                const stmt = self.store.getCFStmt(compute.stmt);
                if (stmt == .set_local) {
                    try self.pending.append(self.allocator, stmt.set_local.value);
                } else if (KnownTagJump.knownDefOf(self.store, stmt)) |def| switch (def) {
                    .tag, .literal => return true,
                    .not, .alias, .discriminant_of => |source| try self.pending.append(self.allocator, source),
                };
                cursor = compute.previous.get();
            }
        }
        return false;
    }

    /// Record every statement and count the edges into it.
    fn walk(self: *Pass, body: CFStmtId) Allocator.Error!void {
        var work = std.ArrayList(CFStmtId).empty;
        defer work.deinit(self.allocator);
        try work.append(self.allocator, body);
        while (work.pop()) |stmt_id| {
            const reached = try self.reached.getOrPut(stmt_id);
            if (reached.found_existing) {
                reached.value_ptr.edges += 1;
                continue;
            }
            reached.value_ptr.* = .{};
            try self.stmts.append(self.allocator, stmt_id);
            try self.noteStmt(stmt_id, self.store.getCFStmt(stmt_id), reached.value_ptr);
            try BodyClone.appendSuccessors(self.store, &work, stmt_id, self.allocator);
        }
    }

    /// Record a statement that only computes its target, or a switch. Any
    /// other statement needs what it reads, and keeps the locals it defines.
    fn noteStmt(self: *Pass, stmt_id: CFStmtId, stmt: LIR.CFStmt, reached: *Reached) Allocator.Error!void {
        if (self.computeNext(stmt)) |next| {
            const target = BodyClone.definedTarget(stmt).?;
            const index: u32 = @intCast(self.computes.items.len);
            const last = try self.last_compute.getOrPut(target);
            try self.computes.append(self.allocator, .{
                .stmt = stmt_id,
                .target = target,
                .next = next,
                .previous = if (last.found_existing) .some(last.value_ptr.*) else .none,
            });
            last.value_ptr.* = index;
            reached.role = .{ .compute = index };
            return;
        }
        const store = self.store;
        switch (stmt) {
            .switch_stmt => {
                reached.role = .{ .decision = @intCast(self.decisions.items.len) };
                try self.decisions.append(self.allocator, .{ .stmt = stmt_id });
                return;
            },
            .join => |join| {
                if (join.params.len != 0) try self.joins.append(self.allocator, stmt_id);
                const extra = store.stmtRowOrDefault(join.extra);
                try self.needSpan(extra.retained);
                try self.needSpan(extra.maybe_uninitialized_params);
                try self.needSpan(extra.maybe_uninitialized_conditions);
                return;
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
        try BodyClone.tryForEachStmtRead(store, stmt, self, Pass.need);
        try BodyClone.tryForEachStmtDef(store, stmt, self, Pass.need);
    }

    /// Find what every arm of a switch goes on to, or need the switch when
    /// they go on to different things.
    fn findOutcome(self: *Pass, index: u32) Allocator.Error!void {
        const switch_stmt = self.store.getCFStmtImmediate(self.decisions.items[index].stmt).switch_stmt;
        const branches = self.store.getCFSwitchBranches(switch_stmt.branches);
        const arms: u32 = @intCast(branches.len + 1);
        self.ends.clearRetainingCapacity();
        // The continuation has an edge from the switch itself.
        if (switch_stmt.continuation) |continuation| try self.addEnd(.{ .stmt = continuation, .edges = 1, .arms = 0 });
        var agree = try self.follow(switch_stmt.default_branch, index, arms);
        for (0..branches.len) |branch_index| {
            if (!agree) break;
            agree = try self.follow(GuardedList.at(branches, branch_index).body, index, arms);
        }
        var outcome: ?Outcome = null;
        for (self.ends.items) |end| {
            if (end.arms == 0) continue;
            if (outcome) |first| {
                agree = agree and self.jumpAlike(end.stmt, first.stmt);
            } else outcome = end;
        }
        if (!agree) return self.needDecision(.some(index));
        self.decisions.items[index].outcome = outcome.?;
    }

    fn addEnd(self: *Pass, end: Outcome) Allocator.Error!void {
        self.reached.getPtr(end.stmt).?.end = @intCast(self.ends.items.len);
        try self.ends.append(self.allocator, end);
    }

    /// Follow an arm of a switch with `arms` arms through statements that
    /// only compute values and switches that decide only those, and record in
    /// `ends` where it stops: where all the arms have come together, at a
    /// statement something else also leads to, or at one that does more. Arms
    /// that come together earlier go on as one. Returns whether the arms may
    /// still all go on to the same thing.
    fn follow(self: *Pass, arm: CFStmtId, decision: u32, arms: u32) Allocator.Error!bool {
        var at: Outcome = .{ .stmt = arm, .edges = 1, .arms = 1 };
        while (true) {
            const reached = self.reached.getPtr(at.stmt).?;
            if (reached.end < self.ends.items.len and self.ends.items[reached.end].stmt == at.stmt) {
                const earlier = self.ends.swapRemove(reached.end);
                if (reached.end < self.ends.items.len) {
                    self.reached.getPtr(self.ends.items[reached.end].stmt).?.end = reached.end;
                }
                at.edges += earlier.edges;
                at.arms += earlier.arms;
            }
            if (at.arms < arms and at.edges == reached.edges) switch (reached.role) {
                .kept => {},
                .compute => |index| {
                    const compute = &self.computes.items[index];
                    compute.decision = .some(decision);
                    at = .{ .stmt = compute.next, .edges = 1, .arms = at.arms };
                    continue;
                },
                .decision => |index| {
                    const inner = &self.decisions.items[index];
                    if (inner.outcome) |outcome| {
                        inner.decision = .some(decision);
                        at = .{ .stmt = outcome.stmt, .edges = outcome.edges, .arms = at.arms };
                        continue;
                    }
                },
            };
            try self.addEnd(at);
            // Nothing more arrives at a statement all edges into are
            // accounted for, so only a jump can still match another arm's.
            return at.arms == arms or at.edges < reached.edges or self.store.getCFStmtImmediate(at.stmt).* == .jump;
        }
    }

    /// Whether two statements are jumps to the same join.
    fn jumpAlike(self: *const Pass, a: CFStmtId, b: CFStmtId) bool {
        const a_stmt = self.store.getCFStmtImmediate(a);
        const b_stmt = self.store.getCFStmtImmediate(b);
        return a_stmt.* == .jump and b_stmt.* == .jump and a_stmt.jump.target == b_stmt.jump.target;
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

    /// Need a switch's condition, and the switches it is in an arm of.
    fn needDecision(self: *Pass, first: collections.OptionalU32) Allocator.Error!void {
        var cursor = first;
        while (cursor.get()) |index| {
            const decision = &self.decisions.items[index];
            if (decision.needed) return;
            decision.needed = true;
            cursor = decision.decision;
            try BodyClone.tryForEachStmtRead(self.store, self.store.getCFStmt(decision.stmt), self, Pass.need);
        }
    }

    fn need(self: *Pass, local: LocalId) Allocator.Error!void {
        if ((try self.needed.getOrPut(local)).found_existing) return;
        try self.pending.append(self.allocator, local);
    }

    fn needSpan(self: *Pass, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |index| try self.need(GuardedList.at(locals, index));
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

    /// The first statement at or after `id` that stays. What replaces a
    /// deleted statement comes strictly after it, so a run of deleted ones
    /// ends at one that stays.
    fn resolve(self: *Pass, id: CFStmtId) CFStmtId {
        var kept = id;
        while (self.deleted.get(kept)) |next| kept = next;
        // Point the run at its end, so edges into it share one pass over it.
        var current = id;
        while (self.deleted.getPtr(current)) |next| {
            current = next.*;
            next.* = kept;
        }
        return kept;
    }
};

test {
    std.testing.refAllDecls(@This());
}
