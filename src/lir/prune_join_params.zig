//! Removes join parameters that no statement reads, and join parameters that
//! only ever hold one value.
//!
//! Lowering carries every `var` an `if` or `match` reassigns out of the
//! construct as a join parameter, whether or not anything reads the variable
//! afterwards. A parameter nothing reads is still written on every entry, and
//! that `set_local` is a use of the written value after everything that
//! precedes it on the entry path. When the entry path passes the same value to
//! a consuming call first, ARC must retain it for the call so the write still
//! has a value to store, and the call sees a shared value it must copy.
//!
//! This pass runs after direct LIR lowering and before ARC insertion. A join
//! parameter qualifies when no live statement reads it and every write to it
//! is an explicit `set_local`: the parameter is removed from its join, and
//! each of its writes is deleted by routing the write's incoming edges to the
//! write's successor. A pure definition whose target nothing live reads is
//! dead, and its reads are not live: a join body that binds an unread
//! variable's value to a local nothing uses still leaves the variable unread.
//! Every round in a procedure with join parameters deletes the dead
//! definitions, whether or not a parameter qualifies, since a dead alias is
//! still a read ARC keeps its value alive for. A procedure without join
//! parameters is left unchanged.
//!
//! Deleting a write can leave the written value unread. When that value is
//! defined once, by a statement that only computes it from its operands, the
//! definition is deleted too, and so on back through its operands: a write's
//! value is often a fresh read of the variable's current value, and that read,
//! left after a consuming call, would keep the call's argument shared just as
//! the write did. A written value that is itself a join parameter qualifies in
//! the same round, so a chain of nested joins is pruned in one walk of the
//! body; the pass repeats only until a round changes nothing.
//!
//! A parameter that every write sets to one value defined outside the web of
//! parameters passing it around, or to itself, holds that value whenever its
//! join's body runs. A loop's list is the common case: the skip edges of an
//! iterator chain meet at a join that carries the list to the loop head, so
//! the loop and that join each hand it back to the other unchanged. Such a
//! parameter leaves its join and becomes an alias of the value, defined where
//! the join's body starts, so later passes and the backends see a value the
//! loop does not change. The values are solved over all parameters together,
//! each starting out unknown, which is what lets parameters that only pass a
//! value to one another agree on it. Each parameter's value is lowered at most
//! twice (to the one value, then to none), so the solution takes work linear
//! in the writes.
//!
//! A parameter is never removed when anything reads it outside an operand
//! position: a join's retained or maybe-uninitialized lists. A procedure argument that is also a join parameter is defined by
//! the call as well as by its writes, so it is never removed either.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

const LocalSet = collections.DenseMap(LocalId, void);

/// What every write seen so far gives a parameter.
const Held = union(enum) {
    /// Only itself, or parameters that hold nothing yet.
    unknown,
    /// This one value, which is not a parameter.
    value: LocalId,
    /// More than one value.
    varies,
};

/// A write whose value is read from a parameter, chained to the parameter's
/// next such write: when what the parameter holds lowers, the write's target
/// is revisited. `read` is the alias the read defined, if it went through one.
/// A parameter that varies is written again only by an edge into its join,
/// which ends the scope of the alias, so the alias still names one value.
const Forward = struct { target: LocalId, read: ?LocalId, next: collections.OptionalU32 };

/// Where a written value comes from: a candidate parameter, read through the
/// single-definition alias `read` unless written directly, or another local.
const Source = struct { local: LocalId, read: ?LocalId = null };

/// One `set_local`, chained to the next write of its target.
const Write = struct { stmt: CFStmtId, next: collections.OptionalU32 };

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
    stmts: std.ArrayList(CFStmtId) = .empty,
    reads: collections.DenseMap(LocalId, u32),
    /// Parameters of any reachable join.
    params: LocalSet,
    /// Locals read somewhere other than an operand position, or defined by
    /// something other than a join binding or a `set_local`.
    pinned: LocalSet,
    /// Locals read somewhere other than an operand position.
    observed: LocalSet,
    /// Each defined local's defining statement when it has exactly one
    /// definition and that statement is pure, else null.
    defs: collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)),
    /// Pure definitions whose targets nothing live reads.
    dead: std.ArrayList(CFStmtId) = .empty,
    /// Locals that lost a read to a deleted statement, one entry per read.
    orphans: std.ArrayList(LocalId) = .empty,
    /// Locals with more than one definition, or whose one definition leaves
    /// them uninitialized: no single value stands for one.
    unsettled: LocalSet,
    /// Procedure arguments, which the call defines.
    args: LocalSet,
    /// What each candidate parameter holds.
    held: collections.DenseMap(LocalId, Held),
    /// The first of each parameter's forwarding writes in `forwards`.
    first_forward: collections.DenseMap(LocalId, u32),
    forwards: std.ArrayList(Forward) = .empty,
    /// Parameters whose held value changed and whose forwards are unvisited.
    lowered: std.ArrayList(LocalId) = .empty,
    /// Parameters this round turns into aliases of the value they hold.
    aliased: collections.DenseMap(LocalId, LocalId),
    /// The alias definitions this round adds.
    aliases: std.ArrayList(CFStmtId) = .empty,
    /// Parameters this round removes.
    pruned: LocalSet,
    /// Parameters that qualify and whose writes are not deleted yet.
    qualified: std.ArrayList(LocalId) = .empty,
    /// The first of each parameter's writes in `writes`.
    first_write: collections.DenseMap(LocalId, u32),
    /// Every reachable `set_local` of a parameter, chained by target.
    writes: std.ArrayList(Write) = .empty,
    /// Writes this round deletes, mapped to their successor.
    deleted: collections.DenseMap(CFStmtId, CFStmtId),
    /// Static data slots whose reads can fail.
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,

    fn init(store: *LirStore, proc_id: LIR.LirProcSpecId, allocator: Allocator, guarded_reads: ?*const std.DynamicBitSetUnmanaged) Pass {
        return .{
            .store = store,
            .proc_id = proc_id,
            .allocator = allocator,
            .guarded_reads = guarded_reads,
            .reads = collections.DenseMap(LocalId, u32).init(allocator),
            .params = LocalSet.init(allocator),
            .pinned = LocalSet.init(allocator),
            .observed = LocalSet.init(allocator),
            .defs = collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)).init(allocator),
            .unsettled = LocalSet.init(allocator),
            .args = LocalSet.init(allocator),
            .held = collections.DenseMap(LocalId, Held).init(allocator),
            .first_forward = collections.DenseMap(LocalId, u32).init(allocator),
            .aliased = collections.DenseMap(LocalId, LocalId).init(allocator),
            .pruned = LocalSet.init(allocator),
            .first_write = collections.DenseMap(LocalId, u32).init(allocator),
            .deleted = collections.DenseMap(CFStmtId, CFStmtId).init(allocator),
        };
    }

    /// A read of a compile-time value whose evaluation can fail: the
    /// compile-time value guards turn it into a crash when it did, so it is a
    /// failure, not a pure definition.
    fn readCanFail(self: *const Pass, stmt: LIR.CFStmt) bool {
        const guarded = self.guarded_reads orelse return false;
        return switch (stmt) {
            .assign_literal => |assign| switch (assign.value) {
                .static_data => |read| guarded.isSet(@backingInt(read.id)),
                .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal, .proc_ref => false,
            },
            .init_uninitialized, .assign_ref, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => false,
        };
    }

    fn deinit(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.reads.deinit();
        self.params.deinit();
        self.pinned.deinit();
        self.observed.deinit();
        self.defs.deinit();
        self.orphans.deinit(self.allocator);
        self.dead.deinit(self.allocator);
        self.unsettled.deinit();
        self.args.deinit();
        self.held.deinit();
        self.first_forward.deinit();
        self.forwards.deinit(self.allocator);
        self.lowered.deinit(self.allocator);
        self.aliased.deinit();
        self.aliases.deinit(self.allocator);
        self.pruned.deinit();
        self.qualified.deinit(self.allocator);
        self.first_write.deinit();
        self.writes.deinit(self.allocator);
        self.deleted.deinit();
    }

    /// Prune every parameter that qualifies now and delete every dead
    /// definition; report whether anything changed.
    fn round(self: *Pass) Allocator.Error!bool {
        self.stmts.clearRetainingCapacity();
        self.reads.clearRetainingCapacity();
        self.params.clearRetainingCapacity();
        self.pinned.clearRetainingCapacity();
        self.observed.clearRetainingCapacity();
        self.defs.clearRetainingCapacity();
        self.orphans.clearRetainingCapacity();
        self.dead.clearRetainingCapacity();
        self.unsettled.clearRetainingCapacity();
        self.args.clearRetainingCapacity();
        self.held.clearRetainingCapacity();
        self.first_forward.clearRetainingCapacity();
        self.forwards.clearRetainingCapacity();
        self.aliased.clearRetainingCapacity();
        self.aliases.clearRetainingCapacity();
        self.pruned.clearRetainingCapacity();
        self.qualified.clearRetainingCapacity();
        self.first_write.clearRetainingCapacity();
        self.writes.clearRetainingCapacity();
        self.deleted.clearRetainingCapacity();

        const store = self.store;
        const proc = store.getProcSpecImmediate(self.proc_id);
        const body = proc.body.get() orelse return false;

        const args = store.getLocalSpan(proc.args);
        for (0..args.len) |index| {
            try self.pinDefinition(GuardedList.at(args, index));
            try self.args.put(GuardedList.at(args, index), {});
        }

        var walk = try BodyClone.ReachableStmts.initWithAllocator(store, body, self.allocator);
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            try self.stmts.append(self.allocator, stmt_id);
            const stmt = store.getCFStmt(stmt_id);
            try BodyClone.tryForEachStmtRead(store, stmt, &self.reads, noteRead);
            switch (stmt) {
                .join => |join| {
                    const params = store.getLocalSpan(join.params);
                    for (0..params.len) |index| {
                        const param = GuardedList.at(params, index);
                        // One value cannot stand at the head of two joins.
                        if ((try self.params.getOrPut(param)).found_existing) try self.unsettled.put(param, {});
                    }
                    const extra = store.stmtRowOrDefault(join.extra);
                    try self.pinSpan(extra.retained);
                    try self.pinSpan(extra.maybe_uninitialized_params);
                    try self.pinSpan(extra.maybe_uninitialized_conditions);
                },
                .set_local => {},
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
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .jump,
                .ret,
                .crash,
                => try BodyClone.tryForEachStmtDef(store, stmt, self, Pass.pinDefinition),
            }
        }

        if (self.params.count() == 0) return false;
        for (self.stmts.items) |stmt_id| {
            var defs: DefCollector = .{ .pass = self, .stmt = stmt_id };
            try BodyClone.tryForEachStmtDef(store, store.getCFStmt(stmt_id), &defs, DefCollector.note);
        }
        try self.markDeadDefs();

        for (self.stmts.items) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .set_local) continue;
            const first = try self.first_write.getOrPut(stmt.set_local.target);
            try self.writes.append(self.allocator, .{ .stmt = stmt_id, .next = if (first.found_existing) .some(first.value_ptr.*) else .none });
            first.value_ptr.* = @intCast(self.writes.items.len - 1);
        }

        var params = self.params.iterator();
        while (params.next()) |entry| {
            if ((self.reads.get(entry.key_ptr.*) orelse 0) == 0) try self.qualify(entry.key_ptr.*);
        }
        try self.findSingleValueParams();
        if (self.qualified.items.len == 0 and self.dead.items.len == 0) return false;

        for (self.dead.items) |def_id| try self.deleted.put(def_id, pureNext(store.getCFStmt(def_id)).?);
        try self.pruneQualified();
        for (self.stmts.items) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .join) try self.pruneJoinParams(stmt_id, stmt.join.params);
        }

        for (self.stmts.items) |stmt_id| {
            if (self.deleted.contains(stmt_id)) continue;
            BodyClone.redirectSuccessors(store, stmt_id, self, resolve);
        }
        for (self.aliases.items) |stmt_id| BodyClone.redirectSuccessors(store, stmt_id, self, resolve);
        store.getProcSpecPtr(self.proc_id).body = .some(resolve(self, body));
        return true;
    }

    /// Find the parameters that hold one value and queue each for removal,
    /// counting the read its alias makes of the value.
    fn findSingleValueParams(self: *Pass) Allocator.Error!void {
        for (self.writes.items) |write| {
            const set = self.store.getCFStmt(write.stmt).set_local;
            if (!self.isCandidate(set.target)) continue;
            const source = self.valueSource(set.value);
            if (self.isCandidate(source.local)) {
                const first = try self.first_forward.getOrPut(source.local);
                try self.forwards.append(self.allocator, .{ .target = set.target, .read = source.read, .next = if (first.found_existing) .some(first.value_ptr.*) else .none });
                first.value_ptr.* = @intCast(self.forwards.items.len - 1);
            } else {
                try self.hold(set.target, if (self.settledValue(source.local)) .{ .value = source.local } else .varies);
            }
        }
        while (self.lowered.pop()) |param| {
            const held = self.held.get(param).?;
            var cursor = self.first_forward.get(param);
            while (cursor) |index| {
                const forward = self.forwards.items[index];
                try self.hold(forward.target, if (held == .varies) if (forward.read) |read| .{ .value = read } else held else held);
                cursor = forward.next.get();
            }
        }

        var entries = self.held.iterator();
        while (entries.next()) |entry| {
            const param = entry.key_ptr.*;
            const value = switch (entry.value_ptr.*) {
                .value => |value| value,
                .unknown, .varies => continue,
            };
            if (self.pruned.contains(param)) continue;
            if (self.store.getLocal(param).layout_idx != self.store.getLocal(value).layout_idx) continue;
            try self.aliased.put(param, value);
            try self.qualify(param);
            try noteRead(&self.reads, value);
        }
    }

    /// Meet what `param` holds with `incoming`, queueing it when that lowers.
    fn hold(self: *Pass, param: LocalId, incoming: Held) Allocator.Error!void {
        const entry = try self.held.getOrPut(param);
        if (!entry.found_existing) entry.value_ptr.* = .unknown;
        const met: Held = switch (entry.value_ptr.*) {
            .unknown => incoming,
            .value => |value| switch (incoming) {
                .unknown => return,
                .value => |other| if (value == other) return else .varies,
                .varies => .varies,
            },
            .varies => return,
        };
        if (met == .unknown) return;
        entry.value_ptr.* = met;
        try self.lowered.append(self.allocator, param);
    }

    /// Whether every definition of `local` is a write into its one join. A
    /// dynamic parameter owns storage, so an alias cannot stand for it.
    fn isCandidate(self: *const Pass, local: LocalId) bool {
        return self.params.contains(local) and !self.pinned.contains(local) and !self.unsettled.contains(local) and
            self.store.getLocal(local).dyn == null;
    }

    /// Whether `local` has the same value wherever it is defined.
    fn settledValue(self: *const Pass, local: LocalId) bool {
        if (self.params.contains(local) or self.observed.contains(local) or self.unsettled.contains(local)) return false;
        return self.args.contains(local) != self.defs.contains(local);
    }

    /// Follow `value` back through aliases that are each defined once, to the
    /// candidate parameter or the local that is no such alias it was read from.
    /// The walk stops short of a parameter that is not a candidate, since only
    /// the alias names the value read from it.
    fn valueSource(self: *const Pass, value: LocalId) Source {
        var current = value;
        while (true) {
            if (self.params.contains(current)) return .{ .local = current };
            const def_id = (self.defs.get(current) orelse return .{ .local = current }).get() orelse return .{ .local = current };
            const stmt = self.store.getCFStmt(def_id);
            if (stmt != .assign_ref or stmt.assign_ref.op.kind != .local) return .{ .local = current };
            const source = stmt.assign_ref.op.source;
            if (self.isCandidate(source)) return .{ .local = source, .read = current };
            if (!self.settledValue(source)) return .{ .local = current };
            current = source;
        }
    }

    /// Collect every pure definition nothing live reads, withdrawing its own
    /// reads so the definitions it alone fed are dead in turn.
    fn markDeadDefs(self: *Pass) Allocator.Error!void {
        var defs = self.defs.iterator();
        while (defs.next()) |entry| {
            if ((self.reads.get(entry.key_ptr.*) orelse 0) == 0) try self.markDead(entry.key_ptr.*);
        }
        while (self.orphans.pop()) |local| {
            const reads = self.reads.getPtr(local).?;
            reads.* -= 1;
            if (reads.* == 0) try self.markDead(local);
        }
    }

    fn markDead(self: *Pass, local: LocalId) Allocator.Error!void {
        if (self.observed.contains(local) or self.params.contains(local)) return;
        const def_id = (self.defs.get(local) orelse return).get() orelse return;
        try self.dead.append(self.allocator, def_id);
        try BodyClone.tryForEachStmtRead(self.store, self.store.getCFStmt(def_id), self, Pass.noteOrphan);
    }

    /// Record `param` for removal unless a read outside an operand position
    /// or a definition other than a write keeps it.
    fn qualify(self: *Pass, param: LocalId) Allocator.Error!void {
        if (self.pinned.contains(param)) return;
        if ((try self.pruned.getOrPut(param)).found_existing) return;
        try self.qualified.append(self.allocator, param);
    }

    /// Delete the writes of every qualified parameter, and whatever that
    /// leaves unread: a pure definition, followed through its own operands,
    /// or a parameter, whose writes go the same way.
    fn pruneQualified(self: *Pass) Allocator.Error!void {
        const store = self.store;
        while (true) {
            if (self.qualified.pop()) |param| {
                var next_write = self.first_write.get(param);
                while (next_write) |cursor| : (next_write = self.writes.items[cursor].next.get()) {
                    const write = self.writes.items[cursor].stmt;
                    const stmt = store.getCFStmtImmediate(write).set_local;
                    try self.deleted.put(write, stmt.next);
                    try self.orphans.append(self.allocator, stmt.value);
                }
                continue;
            }
            const local = self.orphans.pop() orelse return;
            const reads = self.reads.getPtr(local).?;
            reads.* -= 1;
            if (reads.* != 0) continue;
            if (self.params.contains(local)) {
                try self.qualify(local);
                continue;
            }
            if (self.observed.contains(local)) continue;
            const def_id = (self.defs.get(local) orelse continue).get() orelse continue;
            const def = store.getCFStmt(def_id);
            try self.deleted.put(def_id, pureNext(def).?);
            try BodyClone.tryForEachStmtRead(store, def, self, Pass.noteOrphan);
        }
    }

    fn noteOrphan(self: *Pass, local: LocalId) Allocator.Error!void {
        try self.orphans.append(self.allocator, local);
    }

    fn pruneJoinParams(self: *Pass, join_stmt: CFStmtId, span: LIR.LocalSpan) Allocator.Error!void {
        var kept = std.ArrayList(LocalId).empty;
        defer kept.deinit(self.allocator);
        const params = self.store.getLocalSpan(span);
        for (0..params.len) |index| {
            const param = GuardedList.at(params, index);
            if (!self.pruned.contains(param)) try kept.append(self.allocator, param);
        }
        const param_count = params.len;
        if (kept.items.len == param_count) return;
        const removed = try self.allocator.alloc(LocalId, param_count - kept.items.len);
        defer self.allocator.free(removed);
        var removed_len: usize = 0;
        for (0..param_count) |index| {
            const param = GuardedList.at(params, index);
            if (!self.pruned.contains(param)) continue;
            removed[removed_len] = param;
            removed_len += 1;
        }
        const kept_span = try self.store.addLocalSpan(kept.items);
        self.store.getCFStmtPtr(join_stmt).join.params = kept_span;

        for (removed) |param| {
            const value = self.aliased.get(param) orelse continue;
            if ((self.reads.get(param) orelse 0) == 0) continue;
            const body = self.store.getCFStmt(join_stmt).join.body;
            const alias = try self.store.addCFStmt(.{ .assign_ref = .{
                .target = param,
                .op = .local(value),
                .next = body,
            } }, self.store.stmtOrigin(join_stmt));
            self.store.getCFStmtPtr(join_stmt).join.body = alias;
            try self.aliases.append(self.allocator, alias);
        }
    }

    /// The first statement at or after `id` that this round keeps. Deleted
    /// writes each move strictly forward along their `next` edge, so a run of
    /// them ends at a kept statement.
    fn resolve(self: *Pass, id: CFStmtId) CFStmtId {
        var current = id;
        while (self.deleted.get(current)) |next| current = next;
        return current;
    }

    fn pinSpan(self: *Pass, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |index| {
            const local = GuardedList.at(locals, index);
            try self.pinned.put(local, {});
            try self.observed.put(local, {});
        }
    }

    fn pinDefinition(self: *Pass, local: LocalId) Allocator.Error!void {
        try self.pinned.put(local, {});
    }
};

const DefCollector = struct {
    pass: *Pass,
    stmt: CFStmtId,

    fn note(self: *DefCollector, local: LocalId) Allocator.Error!void {
        const entry = try self.pass.defs.getOrPut(local);
        const stmt = self.pass.store.getCFStmt(self.stmt);
        if (entry.found_existing) {
            entry.value_ptr.* = .none;
            if (!self.pass.params.contains(local)) try self.pass.unsettled.put(local, {});
        } else {
            if (stmt == .init_uninitialized) try self.pass.unsettled.put(local, {});
            entry.value_ptr.* = if (pureNext(stmt) != null and !self.pass.readCanFail(stmt)) .some(self.stmt) else .none;
        }
    }
};

/// The successor of a statement that only computes its target from its
/// operands, with no effect, failure, or divergence; null for any other
/// statement.
fn pureNext(stmt: LIR.CFStmt) ?CFStmtId {
    return switch (stmt) {
        .assign_ref => |assign| assign.next,
        .assign_literal => |assign| assign.next,
        .assign_list => |assign| assign.next,
        .assign_struct => |assign| assign.next,
        .assign_tag => |assign| assign.next,
        .init_uninitialized,
        .set_local,
        .dyn,
        .join,
        .assign_call,
        .assign_call_erased,
        .assign_packed_erased_fn,
        .assign_low_level,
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

fn noteRead(reads: *collections.DenseMap(LocalId, u32), local: LocalId) Allocator.Error!void {
    const entry = try reads.getOrPut(local);
    if (!entry.found_existing) entry.value_ptr.* = 0;
    entry.value_ptr.* += 1;
}

test {
    std.testing.refAllDecls(@This());
}
