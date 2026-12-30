//! Removes join parameters that no statement reads, and those that always hold
//! the value their join was entered with.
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
//! A parameter is never removed when anything reads it outside an operand
//! position: a join's retained or maybe-uninitialized lists, or another
//! dynamic local's metadata (`DynMetadata.noteBeforeArc`), which also keeps a
//! definition. A procedure argument that is also a join parameter is defined by
//! the call as well as by its writes, so it is never removed either.
//!
//! A loop also carries what no pass around it changes: inlining a helper that
//! calls itself makes a parameter of each of its arguments, and a back edge
//! hands on most of them as they are. Once nothing is left to prune, a
//! parameter with one write that stores anything but the parameter itself,
//! placed in the straight line that enters the join, becomes an alias of the
//! written value, bound in front of the join. What the loop does with it is
//! then done with a value the rest of the procedure can see, rather than with
//! one the loop took over: a pass that prepares a loop's lists on entry does
//! not copy a list the code after the loop still reads. Parameters that only
//! hand one value on to each other hold what the group's one write from outside
//! stores, and all but the one it writes become aliases (`joinSteadyGroups`).

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");
const DynMetadata = @import("DynMetadata.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;

const LocalSet = collections.DenseMap(LocalId, void);

/// One `set_local`, chained to the next write of its target.
const Write = struct { stmt: CFStmtId, next: collections.OptionalU32 };

/// The last statement moved in front of `join`.
const Entry = struct { last: CFStmtId, join: CFStmtId };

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
    /// Parameters of more than one of them.
    shared_params: LocalSet,
    /// Statements that enter a join from the aliases moved in front of it.
    entries: std.ArrayList(Entry) = .empty,
    /// `bindSteady`'s work: the entering line's statements, and the writes on
    /// it that become aliases.
    line: std.ArrayList(CFStmtId) = .empty,
    steady: collections.DenseMap(CFStmtId, void),
    /// Locals read somewhere other than an operand position, or defined by
    /// something other than a join binding or a `set_local`.
    pinned: LocalSet,
    /// Locals read somewhere other than an operand position.
    observed: LocalSet,
    /// Locals every use of a dynamic local reads.
    metadata: DynMetadata = .empty,
    /// Each defined local's defining statement when it has exactly one
    /// definition and that statement is pure, else null.
    defs: collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)),
    /// Pure definitions whose targets nothing live reads.
    dead: std.ArrayList(CFStmtId) = .empty,
    /// Locals that lost a read to a deleted statement, one entry per read.
    orphans: std.ArrayList(LocalId) = .empty,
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
            .shared_params = LocalSet.init(allocator),
            .steady = collections.DenseMap(CFStmtId, void).init(allocator),
            .pinned = LocalSet.init(allocator),
            .observed = LocalSet.init(allocator),
            .defs = collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)).init(allocator),
            .pruned = LocalSet.init(allocator),
            .first_write = collections.DenseMap(LocalId, u32).init(allocator),
            .deleted = collections.DenseMap(CFStmtId, CFStmtId).init(allocator),
        };
    }

    fn readCanFail(self: *const Pass, stmt: LIR.CFStmt) bool {
        return readCanFailIn(self.guarded_reads, stmt);
    }

    fn deinit(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.reads.deinit();
        self.params.deinit();
        self.shared_params.deinit();
        self.entries.deinit(self.allocator);
        self.line.deinit(self.allocator);
        self.steady.deinit();
        self.pinned.deinit();
        self.observed.deinit();
        self.metadata.deinit(self.allocator);
        self.defs.deinit();
        self.orphans.deinit(self.allocator);
        self.dead.deinit(self.allocator);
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
        self.shared_params.clearRetainingCapacity();
        self.pinned.clearRetainingCapacity();
        self.observed.clearRetainingCapacity();
        self.metadata.clearRetainingCapacity();
        self.defs.clearRetainingCapacity();
        self.orphans.clearRetainingCapacity();
        self.dead.clearRetainingCapacity();
        self.pruned.clearRetainingCapacity();
        self.qualified.clearRetainingCapacity();
        self.first_write.clearRetainingCapacity();
        self.writes.clearRetainingCapacity();
        self.deleted.clearRetainingCapacity();

        const store = self.store;
        const proc = store.getProcSpecImmediate(self.proc_id);
        const body = proc.body.get() orelse return false;

        const args = store.getLocalSpan(proc.args);
        for (0..args.len) |index| try self.pinDefinition(GuardedList.at(args, index));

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
                        if ((try self.params.getOrPut(param)).found_existing) try self.shared_params.put(param, {});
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
        // A dynamic local's metadata is read wherever the local is, so a
        // descriptor no operand reads still keeps its definition. Every local
        // is an argument, the result, or has a definition, where
        // `DefCollector` notes it.
        for (0..args.len) |index| try self.metadata.noteBeforeArc(self.allocator, store, GuardedList.at(args, index));
        if (proc.dyn_result.get()) |result| try self.metadata.noteBeforeArc(self.allocator, store, result);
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
        if (self.qualified.items.len == 0 and self.dead.items.len == 0) {
            return try self.bindSteady(body) or try self.joinSteadyGroups();
        }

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
        store.getProcSpecPtr(self.proc_id).body = .some(resolve(self, body));
        return true;
    }

    /// Turn each parameter that always holds the value its join was entered
    /// with into an alias of that value in front of the join. Report whether
    /// there was one.
    fn bindSteady(self: *Pass, body: CFStmtId) Allocator.Error!bool {
        const store = self.store;
        self.entries.clearRetainingCapacity();
        for (self.stmts.items) |stmt_id| {
            if (store.getCFStmtImmediate(stmt_id).* == .join) try self.bindSteadyParams(stmt_id);
        }
        if (self.entries.items.len == 0) return false;
        for (self.stmts.items) |stmt_id| {
            if (!self.deleted.contains(stmt_id) or store.getCFStmtImmediate(stmt_id).* == .join) BodyClone.redirectSuccessors(store, stmt_id, self, resolve);
        }
        for (self.entries.items) |entry| BodyClone.linearNextPtr(store.getCFStmtPtr(entry.last)).?.* = entry.join;
        store.getProcSpecPtr(self.proc_id).body = .some(resolve(self, body));
        return true;
    }

    fn bindSteadyParams(self: *Pass, join_stmt: CFStmtId) Allocator.Error!void {
        const store = self.store;
        const join = store.getCFStmtImmediate(join_stmt).join;
        self.steady.clearRetainingCapacity();
        const params = store.getLocalSpan(join.params);
        for (0..params.len) |index| {
            if (self.entryWrite(GuardedList.at(params, index))) |write| try self.steady.put(write, {});
        }
        if (self.steady.count() == 0) return;

        // The line that enters the join: pure definitions, and writes of this
        // join's parameters.
        self.line.clearRetainingCapacity();
        var bound: usize = 0;
        var cursor = join.remainder;
        while (true) {
            const stmt = store.getCFStmt(cursor);
            var own = ReadsParam{ .params = params };
            BodyClone.forEachStmtRead(store, stmt, &own, ReadsParam.visit);
            if (own.found) break;
            const next = if (stmt == .set_local and own.has(stmt.set_local.target)) stmt.set_local.next else pureNext(stmt) orelse break;
            try self.line.append(self.allocator, cursor);
            if (self.steady.contains(cursor)) bound = self.line.items.len;
            cursor = next;
        }
        if (bound == 0) return;

        self.pruned.clearRetainingCapacity();
        const rest = BodyClone.linearNextPtr(store.getCFStmtPtr(self.line.items[bound - 1])).?.*;
        var first: ?CFStmtId = null;
        var moved: ?CFStmtId = null;
        var kept: ?CFStmtId = null;
        for (self.line.items[0..bound]) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt == .set_local and !self.steady.contains(stmt_id)) {
                if (kept) |before| BodyClone.linearNextPtr(store.getCFStmtPtr(before)).?.* = stmt_id else store.getCFStmtPtr(join_stmt).join.remainder = stmt_id;
                kept = stmt_id;
                continue;
            }
            if (stmt == .set_local) {
                const write = stmt.set_local;
                try self.replaceWithAlias(stmt_id, write.target, write.value, write.next);
                try self.deleteOwnWrites(write.target, stmt_id);
                try self.pruned.put(write.target, {});
            }
            if (moved) |before| BodyClone.linearNextPtr(store.getCFStmtPtr(before)).?.* = stmt_id else first = stmt_id;
            moved = stmt_id;
        }
        if (kept) |before| BodyClone.linearNextPtr(store.getCFStmtPtr(before)).?.* = rest else store.getCFStmtPtr(join_stmt).join.remainder = rest;
        try self.pruneJoinParams(join_stmt, join.params);
        try self.deleted.put(join_stmt, first.?);
        try self.entries.append(self.allocator, .{ .last = moved.?, .join = join_stmt });
    }

    /// Parameters that only hand one value on to each other, as a loop's
    /// parameter and that of a match in its body do when every arm keeps the
    /// value, hold what the one write from outside the group stores. Keep the
    /// parameter that write stores into, and make each other one an alias of it
    /// where its join's body begins. Report whether there was one.
    ///
    /// No other parameter of the group can be read before that write: its first
    /// value comes from one of the group. Its body is in the scope of the kept
    /// parameter, because it can jump back to that one's join.
    fn joinSteadyGroups(self: *Pass) Allocator.Error!bool {
        const store = self.store;
        var members = std.ArrayList(LocalId).empty;
        defer members.deinit(self.allocator);
        var index_of = collections.DenseMap(LocalId, u32).init(self.allocator);
        defer index_of.deinit();
        var params = self.params.iterator();
        while (params.next()) |entry| {
            const param = entry.key_ptr.*;
            if (!self.takesOnlyWrites(param)) continue;
            try index_of.put(param, @intCast(members.items.len));
            try members.append(self.allocator, param);
        }
        if (members.items.len < 2) return false;

        var takers = collections.CsrGroups(u32).Builder.init(members.items.len);
        defer takers.deinit(self.allocator);
        var givers = collections.CsrGroups(u32).Builder.init(members.items.len);
        defer givers.deinit(self.allocator);
        for (self.writes.items) |write| {
            const stored = store.getCFStmtImmediate(write.stmt).set_local;
            const taker = index_of.get(stored.target) orelse continue;
            const giver = index_of.get(self.named(stored.value)) orelse continue;
            try takers.add(self.allocator, giver, taker);
            try givers.add(self.allocator, taker, giver);
        }
        var takers_of = try takers.buildReversed(self.allocator);
        defer takers_of.deinit(self.allocator);
        var givers_of = try givers.buildReversed(self.allocator);
        defer givers_of.deinit(self.allocator);
        var arena = std.heap.ArenaAllocator.init(self.allocator);
        defer arena.deinit();
        const groups = try collections.scc.compute(arena.allocator(), takers_of.starts, takers_of.items, givers_of.starts, givers_of.items);

        // The one write into each group from outside it.
        const Entering = union(enum) { none, one: LocalId, several };
        const entering = try arena.allocator().alloc(Entering, groups.count());
        @memset(entering, .none);
        for (self.writes.items) |write| {
            const stored = store.getCFStmtImmediate(write.stmt).set_local;
            const group = groups.component_of[index_of.get(stored.target) orelse continue];
            if (index_of.get(self.named(stored.value))) |giver| {
                if (groups.component_of[giver] == group) continue;
            }
            entering[group] = if (entering[group] == .none) .{ .one = stored.target } else .several;
        }
        self.pruned.clearRetainingCapacity();
        for (self.stmts.items) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .join) continue;
            const before = self.pruned.count();
            const declared = store.getLocalSpan(stmt.join.params);
            for (0..declared.len) |position| {
                const param = GuardedList.at(declared, position);
                const kept = switch (entering[groups.component_of[index_of.get(param) orelse continue]]) {
                    .one => |kept| kept,
                    .none, .several => continue,
                };
                if (kept == param) continue;
                try self.pruned.put(param, {});
                const alias = try store.addCFStmt(.{ .assign_ref = .{
                    .target = param,
                    .op = LIR.RefOp.local(kept),
                    .next = store.getCFStmtImmediate(stmt_id).join.body,
                } }, store.stmtOrigin(stmt_id));
                store.getCFStmtPtr(stmt_id).join.body = alias;
            }
            if (self.pruned.count() != before) try self.pruneJoinParams(stmt_id, stmt.join.params);
        }
        if (self.pruned.count() == 0) return false;
        for (self.writes.items) |write| {
            const stored = store.getCFStmtImmediate(write.stmt).set_local;
            if (self.pruned.contains(stored.target)) try self.deleted.put(write.stmt, stored.next);
        }
        for (self.stmts.items) |stmt_id| {
            if (!self.deleted.contains(stmt_id)) BodyClone.redirectSuccessors(store, stmt_id, self, resolve);
        }
        const proc = store.getProcSpecPtr(self.proc_id);
        proc.body = .some(resolve(self, proc.body.get().?));
        return true;
    }

    fn replaceWithAlias(self: *Pass, stmt_id: CFStmtId, target: LocalId, source: LocalId, next: CFStmtId) Allocator.Error!void {
        try self.store.replaceCFStmt(stmt_id, .{ .assign_ref = .{ .target = target, .op = LIR.RefOp.local(source), .next = next } }, self.store.stmtOrigin(stmt_id));
    }

    /// The only write of `param` that can change it, where nothing else gives
    /// it a value.
    fn entryWrite(self: *Pass, param: LocalId) ?CFStmtId {
        if (!self.takesOnlyWrites(param)) return null;
        var found: ?CFStmtId = null;
        var cursor = self.first_write.get(param);
        while (cursor) |index| : (cursor = self.writes.items[index].next.get()) {
            const write = self.writes.items[index].stmt;
            if (self.aliases(self.store.getCFStmtImmediate(write).set_local.value, param)) continue;
            if (found != null) return null;
            found = write;
        }
        return found;
    }

    /// Whether the writes of `param` are all that gives it a value, and
    /// operands all that read it.
    fn takesOnlyWrites(self: *const Pass, param: LocalId) bool {
        return !self.pinned.contains(param) and !self.metadata.contains(param) and !self.shared_params.contains(param);
    }

    /// Whether `local` names `param`'s value.
    fn aliases(self: *const Pass, local: LocalId, param: LocalId) bool {
        return self.named(local) == param;
    }

    /// The local whose value `local` is another name of, through any number
    /// of names.
    fn named(self: *const Pass, local: LocalId) LocalId {
        var current = local;
        while (self.defs.get(current)) |entry| {
            const stmt = self.store.getCFStmtImmediate(entry.get() orelse break);
            if (stmt.* != .assign_ref or stmt.assign_ref.op.kind != .local or stmt.assign_ref.extra != .none) break;
            current = stmt.assign_ref.op.source;
        }
        return current;
    }

    /// Delete every write of `param` but `kept`.
    fn deleteOwnWrites(self: *Pass, param: LocalId, kept: CFStmtId) Allocator.Error!void {
        var cursor = self.first_write.get(param);
        while (cursor) |index| : (cursor = self.writes.items[index].next.get()) {
            const write = self.writes.items[index].stmt;
            if (write != kept) try self.deleted.put(write, self.store.getCFStmtImmediate(write).set_local.next);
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
        if (self.isObserved(local) or self.params.contains(local)) return;
        const def_id = (self.defs.get(local) orelse return).get() orelse return;
        try self.dead.append(self.allocator, def_id);
        try BodyClone.tryForEachStmtRead(self.store, self.store.getCFStmt(def_id), self, Pass.noteOrphan);
    }

    /// Record `param` for removal unless a read outside an operand position
    /// or a definition other than a write keeps it.
    fn qualify(self: *Pass, param: LocalId) Allocator.Error!void {
        if (self.pinned.contains(param) or self.metadata.contains(param)) return;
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
            if (self.isObserved(local)) continue;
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
        if (kept.items.len == params.len) return;
        const kept_span = try self.store.addLocalSpan(kept.items);
        self.store.getCFStmtPtr(join_stmt).join.params = kept_span;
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

    fn isObserved(self: *const Pass, local: LocalId) bool {
        return self.observed.contains(local) or self.metadata.contains(local);
    }

    fn pinDefinition(self: *Pass, local: LocalId) Allocator.Error!void {
        try self.pinned.put(local, {});
    }
};

/// Whether a statement reads one of `params`.
const ReadsParam = struct {
    params: @typeInfo(@TypeOf(LirStore.getLocalSpan)).@"fn".return_type.?,
    found: bool = false,

    fn has(self: *const ReadsParam, local: LocalId) bool {
        for (0..self.params.len) |index| {
            if (GuardedList.at(self.params, index) == local) return true;
        }
        return false;
    }

    fn visit(self: *ReadsParam, local: LocalId) void {
        if (self.has(local)) self.found = true;
    }
};

/// Records each local's defining statement in `Pass.defs`, and notes its
/// metadata.
const DefCollector = struct {
    pass: *Pass,
    stmt: CFStmtId,

    fn note(self: *DefCollector, local: LocalId) Allocator.Error!void {
        const entry = try self.pass.defs.getOrPut(local);
        if (entry.found_existing) {
            entry.value_ptr.* = .none;
        } else {
            const stmt = self.pass.store.getCFStmt(self.stmt);
            entry.value_ptr.* = if (pureNext(stmt) != null and !self.pass.readCanFail(stmt)) .some(self.stmt) else .none;
            try self.pass.metadata.noteBeforeArc(self.pass.allocator, self.pass.store, local);
        }
    }
};

/// A read of a compile-time value whose evaluation can fail: the
/// compile-time value guards turn it into a crash when it did, so it is a
/// failure, not a pure definition. `guarded_reads` holds the static data slots
/// whose reads can fail.
pub fn readCanFailIn(guarded_reads: ?*const std.DynamicBitSetUnmanaged, stmt: LIR.CFStmt) bool {
    const guarded = guarded_reads orelse return false;
    return switch (stmt) {
        .assign_literal => |assign| switch (assign.value) {
            .static_data => |read| guarded.isSet(@backingInt(read.id)),
            .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal, .proc_ref => false,
        },
        .init_uninitialized, .assign_ref, .assign_call, .assign_call_erased, .assign_packed_erased_fn, .assign_low_level, .assign_list, .assign_struct, .assign_tag, .store_struct, .store_tag, .set_local, .dyn, .debug, .expect, .expect_err, .runtime_error, .comptime_exhaustiveness_failed, .incref, .decref, .decref_if_initialized, .free, .switch_stmt, .switch_initialized_payload, .str_match, .str_match_set, .join, .jump, .ret, .crash => false,
    };
}

/// The successor of a statement that only computes its target from its
/// operands, with no effect, failure, or divergence; null for any other
/// statement.
pub fn pureNext(stmt: LIR.CFStmt) ?CFStmtId {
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

const TestProgram = @import("test_program.zig");

/// A loop over a counter and two lists: `kept`, which every round hands on, and
/// `changed`, which every round gives its other list where `swaps`.
fn loopOverLists(program: *TestProgram, swaps: bool) Allocator.Error!LIR.LirProcSpecId {
    const limit = try program.local(.u64);
    const a = try program.local(program.list);
    const b = try program.local(program.list);
    const at = try program.local(.u64);
    const kept = try program.local(program.list);
    const changed = try program.local(program.list);
    const next = try program.local(.u64);
    const again = try program.local(program.list);
    const done = try program.local(.u8);
    const pair = try program.record(&.{ program.list, program.list });
    const result = try program.local(pair);

    const leave = try program.build(result, &.{ kept, changed }, try program.ret(result));
    const back = try program.set(at, next, try program.set(kept, again, try program.set(changed, if (swaps) kept else changed, try program.jump(0))));
    const round = try program.alias(again, kept, try program.lowLevel(next, .num_int_add_wrap, &.{ at, limit }, back));
    const body = try program.lowLevel(done, .num_is_gte, &.{ at, limit }, try program.branch(done, leave, round));
    const enter = try program.set(at, limit, try program.set(kept, a, try program.set(changed, b, try program.jump(0))));
    return program.proc(&.{ limit, a, b }, try program.join(0, &.{ at, kept, changed }, body, enter), pair);
}

test "a loop carries only what a round can change" {
    for ([_]bool{ false, true }) |swaps| {
        var program = try TestProgram.init();
        defer program.deinit();
        const looping = try loopOverLists(&program, swaps);
        try runProc(&program.store, looping, std.testing.allocator, null);
        const entered = try program.first(program.bodyOf(looping), .join);
        const params = program.store.getLocalSpan(program.store.getCFStmt(entered).join.params);
        // The counter stays in both, and a list every round may replace too.
        try std.testing.expectEqual(if (swaps) @as(usize, 2) else 1, params.len);
    }
}

test "loop variables that only hand one value to each other become one" {
    // The loop's `kept` goes to an inner join's `held`, and `held` back to
    // `kept`. Where the inner join can also be given `b`, both can change.
    for ([_]bool{ false, true }) |replaced| {
        var program = try TestProgram.init();
        defer program.deinit();
        const a = try program.local(program.list);
        const b = try program.local(program.list);
        const cond = try program.local(.u64);
        const kept = try program.local(program.list);
        const held = try program.local(program.list);
        const length = try program.local(.u64);
        const again = try program.set(kept, held, try program.jump(0));
        const other = try program.set(held, if (replaced) b else kept, try program.jump(1));
        const same = try program.set(held, kept, try program.jump(1));
        const inner = try program.join(1, &.{held}, again, try program.branch(cond, same, other));
        const body = try program.lowLevel(length, .list_len, &.{kept}, try program.branch(length, try program.ret(kept), inner));
        const looping = try program.proc(&.{ a, b, cond }, try program.join(0, &.{kept}, body, try program.set(kept, a, try program.jump(0))), program.list);
        try runProc(&program.store, looping, std.testing.allocator, null);
        try std.testing.expectEqual(if (replaced) @as(usize, 4) else 0, try program.count(looping, .set_local));
    }
}
