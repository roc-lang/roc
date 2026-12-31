//! Gives each path that fails after passing on a value it built an exit of its
//! own (design.md "Own Exits").
//!
//! A callee that fails can hand back what it was given. Where the caller gave
//! it a record or a tag it built out of its own parameters, that value then
//! holds the units the caller hands back in turn. Two paths that come to one
//! return holding the same parameter in different values leave that return
//! nothing it could say for both, so the parameter would be released instead,
//! and its caller would have to keep another reference and copy.
//!
//! Lowering often sends every failure of a procedure to one join that makes an
//! error and returns it. In a procedure that passes on a value it built, each
//! jump to a join whose body is a straight line of reads, literals, records and
//! tags ending in a return takes a copy of that body, except one jump, which
//! keeps the join. Paths can also come together without a jump, where two
//! branches or a branch and a join's body lead to one statement. What is left
//! from there to the return, or to the jump to an exit, is copied for each of
//! them but one in the same way.
//!
//! Every other procedure keeps its shared exits. But one path may hand back what
//! another used up, so where paths come together at a lone return, or at a jump
//! to one, each gets its own if the procedure returns more than one outcome.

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
const LocalId = LIR.LocalId;

/// Copy the shared exits of every procedure that passes on a value it built, and
/// the shared returns of every one with more than one outcome.
pub fn run(allocator: Allocator, store: *LirStore, layouts: *const layout_mod.Store) Allocator.Error!void {
    var walks = BodyClone.AnalysisScratch.init(allocator);
    defer walks.deinit();
    var pass: Pass = .{
        .allocator = allocator,
        .store = store,
        .built = .init(allocator),
        .exits = .init(allocator),
        .before = .init(allocator),
        .entries = .init(allocator),
        .own = .init(allocator),
        .clones = .init(allocator),
    };
    defer pass.deinit();
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        const body = BodyClone.rewritableProcBody(store, proc_id) orelse continue;
        const ways: SharedWays = if (BodyClone.returnsVariants(layouts, store.getProcSpec(proc_id))) .returns else .none;
        try pass.runProc(proc_id, body, ways, &walks);
    }
}

/// Which shared ways out of a procedure are split.
const SharedWays = enum {
    none,
    /// The returns and the jumps to one, but not what is made in front of them.
    returns,
    all,
};

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    /// The records and tags the procedure builds out of other values.
    built: collections.DenseMap(LocalId, void),
    /// The joins of the procedure whose body is a small exit.
    exits: collections.DenseMap(LIR.JoinPointId, Exit),
    /// The jumps of the procedure, in the order the walk found them.
    jumps: std.ArrayList(CFStmtId) = .empty,
    /// The statement that goes straight on to each statement of the procedure,
    /// or null where a branch, a join or more than one statement leads to it.
    before: collections.DenseMap(CFStmtId, ?CFStmtId),
    /// The direct calls of the procedure.
    calls: std.ArrayList(CFStmtId) = .empty,
    /// How many returns and jumps the procedure has, and how many edges lead to
    /// them.
    end_count: u32 = 0,
    end_entries: u32 = 0,
    /// How many edges lead to each statement of the procedure, and then how many
    /// of those to each shared way out have been settled.
    entries: collections.DenseMap(CFStmtId, u32),
    /// The statements of the procedure that more than one edge leads to.
    shared: std.ArrayList(CFStmtId) = .empty,
    /// The statements of the procedure that a shared way out follows.
    before_shared: std.ArrayList(CFStmtId) = .empty,
    /// What a statement being changed leads to, and what it is to lead to.
    follows: std.ArrayList(CFStmtId) = .empty,
    redirects: std.ArrayList(Redirect) = .empty,
    /// The locals the exit being copied defines, its parameters among them.
    own: collections.DenseMap(LocalId, void),
    clones: BodyClone.CloneScratch,
    /// The locals added to the procedure.
    added: std.ArrayList(LocalId) = .empty,
    /// The writes that lead to the jump being replaced, last first.
    run_writes: std.ArrayList(CFStmtId) = .empty,

    const Exit = struct {
        body: CFStmtId,
        params: LIR.LocalSpan,
        /// Whether the body only returns. Each jump to it already says what it
        /// hands back.
        only_returns: bool,
        jumps: u32 = 0,
    };

    const Redirect = struct { from: CFStmtId, to: CFStmtId, taken: bool = false };

    fn deinit(self: *Pass) void {
        self.built.deinit();
        self.exits.deinit();
        self.jumps.deinit(self.allocator);
        self.before.deinit();
        self.entries.deinit();
        self.shared.deinit(self.allocator);
        self.before_shared.deinit(self.allocator);
        self.follows.deinit(self.allocator);
        self.redirects.deinit(self.allocator);
        self.calls.deinit(self.allocator);
        self.own.deinit();
        self.clones.deinit();
        self.added.deinit(self.allocator);
        self.run_writes.deinit(self.allocator);
    }

    fn runProc(self: *Pass, proc_id: LIR.LirProcSpecId, body: CFStmtId, unbuilt_ways: SharedWays, walks: *BodyClone.AnalysisScratch) Allocator.Error!void {
        const store = self.store;
        try self.collect(body, walks);
        self.added.clearRetainingCapacity();
        if (!self.passesBuiltValue()) {
            // A return without a value made in front of it adds no locals.
            if (unbuilt_ways != .none and self.end_entries > self.end_count) _ = try self.splitSharedTails(body, unbuilt_ways, walks);
            return;
        }
        if (try self.splitSharedTails(body, .all, walks)) try self.collect(body, walks);
        var found_before = false;
        for (self.jumps.items) |jump| {
            const exit = self.exits.getPtr(store.getCFStmtImmediate(jump).jump.target) orelse continue;
            exit.jumps += 1;
            if (exit.jumps == 1 or exit.only_returns) continue;
            if (!found_before and exit.params.len != 0) {
                try self.collectBefore(body, walks);
                found_before = true;
            }
            try self.copyExit(jump, exit.*);
        }
        try BodyClone.addFrameLocals(self.allocator, store, proc_id, self.added.items);
    }

    /// Find what the procedure with the body `body` builds and calls, and its
    /// exits with the jumps to them.
    fn collect(self: *Pass, body: CFStmtId, walks: *BodyClone.AnalysisScratch) Allocator.Error!void {
        const store = self.store;
        self.built.clearRetainingCapacity();
        self.exits.clearRetainingCapacity();
        self.jumps.clearRetainingCapacity();
        self.calls.clearRetainingCapacity();
        self.end_count = 0;
        self.end_entries = 0;
        var reachable = try BodyClone.ReachableStmts.initWithScratch(store, body, walks);
        defer reachable.deinit();
        while (try reachable.next()) |stmt_id| {
            const stmt = store.getCFStmtImmediate(stmt_id);
            BodyClone.forEachSuccessor(store, stmt, arrivals, self, countEndEntry);
            try self.collectStmt(stmt_id);
        }
    }

    fn countEndEntry(self: *Pass, follower: CFStmtId) void {
        self.end_entries += @intFromBool(isEnd(self.store.getCFStmtImmediate(follower).*));
    }

    fn isEnd(stmt: LIR.CFStmt) bool {
        return stmt == .ret or stmt == .jump;
    }

    fn collectStmt(self: *Pass, stmt_id: CFStmtId) Allocator.Error!void {
        const store = self.store;
        const stmt = store.getCFStmtImmediate(stmt_id).*;
        self.end_count += @intFromBool(isEnd(stmt));
        switch (stmt) {
            .assign_struct => |record| if (record.fields.len != 0) try self.built.put(record.target, {}),
            .assign_tag => |tag| if (tag.payload != null) try self.built.put(tag.target, {}),
            .assign_call => try self.calls.append(self.allocator, stmt_id),
            .jump => try self.jumps.append(self.allocator, stmt_id),
            .join => |join| if (join.extra == .none and self.isExit(join.body)) {
                const only_returns = store.getCFStmtImmediate(join.body).* == .ret;
                try self.exits.put(join.id, .{ .body = join.body, .params = join.params, .only_returns = only_returns });
            },
            .assign_ref,
            .init_uninitialized,
            .assign_literal,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .set_local,
            .store_struct,
            .store_tag,
            .dyn,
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
            .ret,
            .crash,
            => {},
        }
    }

    /// Find what goes straight on to each statement of `body`.
    fn collectBefore(self: *Pass, body: CFStmtId, walks: *BodyClone.AnalysisScratch) Allocator.Error!void {
        const store = self.store;
        self.before.clearRetainingCapacity();
        var reachable = try BodyClone.ReachableStmts.initWithScratch(store, body, walks);
        defer reachable.deinit();
        while (try reachable.next()) |stmt_id| {
            const straight = BodyClone.linearNextOrNull(store.getCFStmtImmediate(stmt_id).*) != null;
            self.follows.clearRetainingCapacity();
            try BodyClone.appendSuccessorsInOrder(store, &self.follows, stmt_id, self.allocator, arrivals);
            for (self.follows.items) |follower| {
                const entry = try self.before.getOrPut(follower);
                entry.value_ptr.* = if (entry.found_existing or !straight) null else stmt_id;
            }
        }
    }

    /// Give each statement that leads to a shared way out a copy of its own,
    /// except the first. Returns whether anything was copied.
    fn splitSharedTails(self: *Pass, body: CFStmtId, ways: SharedWays, walks: *BodyClone.AnalysisScratch) Allocator.Error!bool {
        const store = self.store;
        self.entries.clearRetainingCapacity();
        self.shared.clearRetainingCapacity();
        {
            var reachable = try BodyClone.ReachableStmts.initWithScratch(store, body, walks);
            defer reachable.deinit();
            while (try reachable.next()) |stmt_id| {
                self.follows.clearRetainingCapacity();
                try BodyClone.appendSuccessorsInOrder(store, &self.follows, stmt_id, self.allocator, arrivals);
                for (self.follows.items) |follower| {
                    const entry = try self.entries.getOrPut(follower);
                    entry.value_ptr.* = if (entry.found_existing) entry.value_ptr.* + 1 else 1;
                    if (entry.value_ptr.* == 2) try self.shared.append(self.allocator, follower);
                }
            }
        }
        self.entries.clearRetainingCapacity();
        for (self.shared.items) |shared| {
            const splits = switch (ways) {
                .none => false,
                .returns => self.isLoneReturn(shared),
                .all => self.isWayOut(shared),
            };
            if (splits) try self.entries.put(shared, 0);
        }
        if (self.entries.count() == 0) return false;

        self.before_shared.clearRetainingCapacity();
        {
            var reachable = try BodyClone.ReachableStmts.initWithScratch(store, body, walks);
            defer reachable.deinit();
            while (try reachable.next()) |stmt_id| {
                self.follows.clearRetainingCapacity();
                try BodyClone.appendSuccessorsInOrder(store, &self.follows, stmt_id, self.allocator, arrivals);
                for (self.follows.items) |follower| {
                    if (!self.entries.contains(follower)) continue;
                    try self.before_shared.append(self.allocator, stmt_id);
                    break;
                }
            }
        }
        for (self.before_shared.items) |stmt_id| {
            self.follows.clearRetainingCapacity();
            self.redirects.clearRetainingCapacity();
            try BodyClone.appendSuccessorsInOrder(store, &self.follows, stmt_id, self.allocator, arrivals);
            for (self.follows.items) |follower| {
                const seen = self.entries.getPtr(follower) orelse continue;
                seen.* += 1;
                const to = if (seen.* == 1) follower else try self.copyTail(follower);
                try self.redirects.append(self.allocator, .{ .from = follower, .to = to });
            }
            const stmt = store.getCFStmtPtr(stmt_id);
            const continuation = if (stmt.* == .switch_stmt) stmt.switch_stmt.continuation else null;
            if (stmt.* == .switch_stmt) stmt.switch_stmt.continuation = null;
            BodyClone.redirectSuccessors(store, stmt_id, self, takeRedirect);
            if (stmt.* == .switch_stmt) stmt.switch_stmt.continuation = continuation;
        }
        return true;
    }

    fn takeRedirect(self: *Pass, from: CFStmtId) CFStmtId {
        for (self.redirects.items) |*redirect| {
            if (redirect.taken or redirect.from != from) continue;
            redirect.taken = true;
            return redirect.to;
        }
        return from;
    }

    fn passesBuiltValue(self: *const Pass) bool {
        for (self.calls.items) |call| {
            const args = self.store.getLocalSpan(self.store.getCFStmtImmediate(call).assign_call.args);
            for (0..args.len) |index| {
                if (self.built.contains(GuardedList.at(args, index))) return true;
            }
        }
        return false;
    }

    /// Whether the code from `start` only makes a value and returns it.
    fn isExit(self: *const Pass, start: CFStmtId) bool {
        var next = start;
        while (true) switch (self.store.getCFStmtImmediate(next).*) {
            inline .assign_ref, .assign_literal, .assign_struct, .assign_tag => |assign| next = assign.next,
            .ret => return true,
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .set_local,
            .store_struct,
            .store_tag,
            .dyn,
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
            .join,
            .jump,
            .crash,
            => return false,
        };
    }

    /// Whether `stmt` is a return, or a jump to a join that only returns.
    fn isLoneReturn(self: *const Pass, stmt: CFStmtId) bool {
        const content = self.store.getCFStmtImmediate(stmt).*;
        if (content != .jump) return content == .ret;
        const exit = self.exits.get(content.jump.target) orelse return false;
        return exit.only_returns;
    }

    /// Whether the code from `start` only makes values on the way to a return,
    /// or to a jump to an exit that reads none of them but its parameters under
    /// their own names.
    fn isWayOut(self: *Pass, start: CFStmtId) bool {
        const store = self.store;
        var next = start;
        const target = while (true) switch (store.getCFStmtImmediate(next).*) {
            inline .assign_ref, .assign_literal, .assign_struct, .assign_tag => |assign| next = assign.next,
            .set_local => |write| {
                if (write.mode != .initialize_join_param) return false;
                next = write.next;
            },
            .ret => return true,
            .jump => |jump| break jump.target,
            .init_uninitialized,
            .assign_call,
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            .store_struct,
            .store_tag,
            .dyn,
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
            .join,
            .crash,
            => return false,
        };
        const exit = self.exits.get(target) orelse return false;
        next = start;
        while (BodyClone.linearNextOrNull(store.getCFStmtImmediate(next).*)) |after| : (next = after) {
            const stmt = store.getCFStmtImmediate(next).*;
            if (stmt == .set_local) continue;
            const made = BodyClone.writtenLocal(stmt).?;
            if (self.isParam(exit.params, made)) continue;
            var reader = exit.body;
            while (true) {
                const read = store.getCFStmtImmediate(reader).*;
                if (BodyClone.stmtReadsLocal(store, read, made)) return false;
                reader = BodyClone.linearNextOrNull(read) orelse break;
            }
        }
        return true;
    }

    fn isParam(self: *const Pass, params: LIR.LocalSpan, local: LocalId) bool {
        const list = self.store.getLocalSpan(params);
        for (0..list.len) |index| {
            if (GuardedList.at(list, index) == local) return true;
        }
        return false;
    }

    /// Copy the code from `start`, a way out, with locals of its own.
    fn copyTail(self: *Pass, start: CFStmtId) Allocator.Error!CFStmtId {
        const store = self.store;
        self.own.clearRetainingCapacity();
        var next = start;
        while (BodyClone.linearNextOrNull(store.getCFStmtImmediate(next).*)) |after| next = after;
        const end = store.getCFStmtImmediate(next).*;
        const params = if (end == .jump) self.exits.get(end.jump.target).?.params else LIR.LocalSpan.empty();
        next = start;
        while (BodyClone.linearNextOrNull(store.getCFStmtImmediate(next).*)) |after| : (next = after) {
            const stmt = store.getCFStmtImmediate(next).*;
            // A write of a join parameter gives the join its value.
            if (stmt == .set_local) continue;
            const made = BodyClone.writtenLocal(stmt).?;
            if (!self.isParam(params, made)) try self.own.put(made, {});
        }
        var cloner = try BodyClone.BodyCloner(OwnLocals).initInScratch(store, .{ .own = &self.own }, &self.clones);
        defer cloner.deinit();
        const copy = try cloner.cloneStmt(start);
        try self.added.appendSlice(self.allocator, cloner.new_locals.items);
        return copy;
    }

    /// Put a copy of `exit` in the place of `jump`. The statements that lead to
    /// the jump and give its parameters their values define the copy's own
    /// locals instead.
    fn copyExit(self: *Pass, jump: CFStmtId, exit: Exit) Allocator.Error!void {
        const store = self.store;
        self.own.clearRetainingCapacity();
        self.run_writes.clearRetainingCapacity();
        const params = store.getLocalSpan(exit.params);
        for (0..params.len) |index| try self.own.put(GuardedList.at(params, index), {});
        var at = jump;
        while (self.run_writes.items.len < params.len) {
            const write = (self.before.get(at) orelse return) orelse return;
            const stmt = store.getCFStmtImmediate(write).*;
            for (0..params.len) |index| {
                if (BodyClone.stmtReadsLocal(store, stmt, GuardedList.at(params, index))) return;
            }
            if (BodyClone.definedTarget(stmt)) |target| {
                if (self.own.contains(target)) try self.run_writes.append(self.allocator, write);
            }
            at = write;
        }
        var next = exit.body;
        while (BodyClone.writtenLocal(store.getCFStmtImmediate(next).*)) |target| {
            try self.own.put(target, {});
            next = BodyClone.linearNext(store.getCFStmt(next));
        }

        var cloner = try BodyClone.BodyCloner(OwnLocals).initInScratch(store, .{ .own = &self.own }, &self.clones);
        defer cloner.deinit();
        const first = try cloner.cloneStmt(exit.body);
        try store.replaceCFStmt(jump, store.getCFStmt(first), store.stmtOrigin(first));
        for (self.run_writes.items) |write| {
            const stmt = store.getCFStmt(write);
            const target = try cloner.mapLocal(BodyClone.definedTarget(stmt).?);
            store.getCFStmtPtr(write).* = BodyClone.defining(stmt, target);
        }
        try self.added.appendSlice(self.allocator, cloner.new_locals.items);
    }
};

/// The edges along which paths come to a statement. A switch's continuation is
/// where its branches come together, which they reach on their own.
const arrivals: BodyClone.EdgeOrder = .{ .switch_edges = .arms_only };

/// Gives a copy of an exit its own version of every local the exit defines.
const OwnLocals = struct {
    own: *const collections.DenseMap(LocalId, void),

    pub fn preserveLocal(self: *OwnLocals, local: LocalId) bool {
        return !self.own.contains(local);
    }
};

const TestProgram = @import("test_program.zig");

/// `|items, fails|` that calls a fallible helper with `[items]` in a record or
/// with `items` itself, and whose two failures share an exit. The exit makes an
/// error, holding what each jump gives it where `with_payload` says so.
fn sharedExit(program: *TestProgram, passes_record: bool, with_payload: bool) Allocator.Error!LIR.LirProcSpecId {
    const pair = try program.record(&.{ program.list, program.list });
    const helper = try program.fallible(if (passes_record) pair else program.list);
    const items = try program.local(program.list);
    const fails = try program.local(.u64);
    const outcome = helper.result;
    const failed = try program.local(outcome);
    const payload = try program.local(program.list);
    const params: []const LocalId = if (with_payload) &.{payload} else &.{};
    const exit = try program.tag(failed, if (with_payload) payload else null, try program.ret(failed));
    const early = if (with_payload) try program.set(payload, items, try program.jump(0)) else try program.jump(0);
    const late = if (with_payload) try program.set(payload, items, try program.jump(0)) else try program.jump(0);

    const called = try program.local(outcome);
    const matched = try program.match(called, try program.ret(called), late);
    const calls = if (passes_record) calls: {
        const both = try program.local(pair);
        break :calls try program.build(both, &.{ items, items }, try program.call(called, helper.proc, &.{ both, fails }, matched));
    } else try program.call(called, helper.proc, &.{ items, fails }, matched);
    const body = try program.join(0, params, exit, try program.branch(fails, early, calls));
    return program.proc(&.{ items, fails }, body, outcome);
}

test "each failure after passing on a built record returns on its own" {
    for ([_]bool{ false, true }) |with_payload| {
        var program = try TestProgram.init();
        defer program.deinit();
        const caller = try sharedExit(&program, true, with_payload);
        try run(std.testing.allocator, &program.store, &program.layouts);
        try std.testing.expectEqual(1, try program.count(caller, .jump));
        try std.testing.expectEqual(2, try program.count(caller, .assign_tag));
        try std.testing.expectEqual(3, try program.count(caller, .ret));
        // The jump that is left still writes the exit's parameter.
        try std.testing.expectEqual(@intFromBool(with_payload), try program.count(caller, .set_local));
    }
}

test "failures keep a shared exit where nothing built was passed on" {
    var program = try TestProgram.init();
    defer program.deinit();
    const caller = try sharedExit(&program, false, false);
    try run(std.testing.allocator, &program.store, &program.layouts);
    try std.testing.expectEqual(2, try program.count(caller, .jump));
    try std.testing.expectEqual(1, try program.count(caller, .assign_tag));
}

test "an exit that runs an operation stays shared" {
    var program = try TestProgram.init();
    defer program.deinit();
    const pair = try program.record(&.{ program.list, program.list });
    const helper = try program.fallible(pair);
    const items = try program.local(program.list);
    const fails = try program.local(.u64);
    const both = try program.local(pair);
    const called = try program.local(helper.result);
    const reversed = try program.local(program.list);
    const failed = try program.local(helper.result);
    const exit = try program.lowLevel(reversed, .list_reverse, &.{items}, try program.tag(failed, reversed, try program.ret(failed)));
    const matched = try program.match(called, try program.ret(called), try program.jump(0));
    const calls = try program.build(both, &.{ items, items }, try program.call(called, helper.proc, &.{ both, fails }, matched));
    const caller = try program.proc(&.{ items, fails }, try program.join(0, &.{}, exit, try program.branch(fails, try program.jump(0), calls)), helper.result);
    try run(std.testing.allocator, &program.store, &program.layouts);
    try std.testing.expectEqual(2, try program.count(caller, .jump));
}

/// A procedure `|items, fails|` that calls a fallible helper with `items` twice
/// in a record.
const SharedWayOut = struct {
    pair: layout_mod.Idx,
    helper: TestProgram.Fallible,
    items: LocalId,
    fails: LocalId,
    /// The error it returns.
    failed: LocalId,

    fn init(program: *TestProgram) Allocator.Error!SharedWayOut {
        const pair = try program.record(&.{ program.list, program.list });
        const helper = try program.fallible(pair);
        return .{
            .pair = pair,
            .helper = helper,
            .items = try program.local(program.list),
            .fails = try program.local(.u64),
            .failed = try program.local(helper.result),
        };
    }

    /// Its body, where failing early goes to `early` and the helper failing to
    /// `late`.
    fn body(self: SharedWayOut, program: *TestProgram, early: CFStmtId, late: CFStmtId) Allocator.Error!CFStmtId {
        const both = try program.local(self.pair);
        const called = try program.local(self.helper.result);
        const matched = try program.match(called, try program.ret(called), late);
        const calls = try program.call(called, self.helper.proc, &.{ both, self.fails }, matched);
        return program.branch(self.fails, early, try program.build(both, &.{ self.items, self.items }, calls));
    }

    fn finish(self: SharedWayOut, program: *TestProgram, start: CFStmtId) Allocator.Error!LIR.LirProcSpecId {
        const caller = try program.proc(&.{ self.items, self.fails }, start, self.helper.result);
        try run(std.testing.allocator, &program.store, &program.layouts);
        return caller;
    }

    /// Expect both failures of `caller` to give a payload to the error they
    /// return: the one it holds, or `param` where the path jumps to the exit.
    fn expectPayloads(self: SharedWayOut, program: *const TestProgram, caller: LIR.LirProcSpecId, param: LocalId) TestProgram.Error!void {
        const decision = program.store.getCFStmt(program.bodyOf(caller)).join.remainder;
        const paths = try program.arms(decision);
        const called = try program.first(paths[1], .assign_call);
        try std.testing.expectEqual(self.helper.proc, program.store.getCFStmt(called).assign_call.proc);
        for ([_]CFStmtId{ paths[0], (try program.arms(called))[1] }) |failure| {
            const held = if (program.first(failure, .assign_tag)) |tag|
                program.store.getCFStmt(tag).assign_tag.payload.?
            else |_|
                param;
            _ = try program.definitionFrom(failure, held);
        }
    }
};

test "branches that lead to one error each make their own" {
    var program = try TestProgram.init();
    defer program.deinit();
    const way = try SharedWayOut.init(&program);
    const failing = try program.tag(way.failed, null, try program.ret(way.failed));
    const caller = try way.finish(&program, try way.body(&program, failing, failing));
    try std.testing.expectEqual(2, try program.count(caller, .assign_tag));
    try std.testing.expectEqual(3, try program.count(caller, .ret));
    // One local for both would have two definitions.
    var defs = try BodyClone.countReachableDefsWithAllocator(&program.store, program.bodyOf(caller), std.testing.allocator);
    defer defs.deinit();
    try std.testing.expectEqual(1, defs.get(way.failed));
}

test "a branch that leads into the body of a shared exit returns on its own" {
    var program = try TestProgram.init();
    defer program.deinit();
    const way = try SharedWayOut.init(&program);
    const exit = try program.tag(way.failed, null, try program.ret(way.failed));
    const body = try way.body(&program, try program.jump(0), exit);
    const caller = try way.finish(&program, try program.join(0, &.{}, exit, body));
    try std.testing.expectEqual(1, try program.count(caller, .jump));
    try std.testing.expectEqual(2, try program.count(caller, .assign_tag));
    try std.testing.expectEqual(3, try program.count(caller, .ret));
}

test "branches that share a jump to an exit each return on their own" {
    var program = try TestProgram.init();
    defer program.deinit();
    const way = try SharedWayOut.init(&program);
    const payload = try program.local(program.list);
    const exit = try program.tag(way.failed, payload, try program.ret(way.failed));
    const failing = try program.set(payload, way.items, try program.jump(0));
    const body = try way.body(&program, failing, failing);
    const caller = try way.finish(&program, try program.join(0, &.{payload}, exit, body));
    try std.testing.expectEqual(1, try program.count(caller, .jump));
    try std.testing.expectEqual(2, try program.count(caller, .assign_tag));
    // The jump that is left still writes the exit's parameter.
    try std.testing.expectEqual(1, try program.count(caller, .set_local));
}

test "a failure returns on its own where any statement gives its exit the payload" {
    const Maker = enum { alias, operation, call };
    for ([_]Maker{ .alias, .operation, .call }) |maker| {
        var program = try TestProgram.init();
        defer program.deinit();
        const way = try SharedWayOut.init(&program);
        const given = try program.local(program.list);
        const same = try program.proc(&.{given}, try program.ret(given), program.list);
        const payload = try program.local(program.list);
        const between = try program.local(program.list);
        const exit = try program.tag(way.failed, payload, try program.ret(way.failed));
        const early = try program.set(payload, way.items, try program.jump(0));
        // Another value is made between the payload and the jump.
        const leaving = try program.alias(between, way.items, try program.jump(0));
        const late = switch (maker) {
            .alias => try program.alias(payload, way.items, leaving),
            .operation => try program.lowLevel(payload, .list_reverse, &.{way.items}, leaving),
            .call => try program.call(payload, same, &.{way.items}, leaving),
        };
        const body = try way.body(&program, early, late);
        const caller = try way.finish(&program, try program.join(0, &.{payload}, exit, body));
        try std.testing.expectEqual(1, try program.count(caller, .jump));
        try std.testing.expectEqual(2, try program.count(caller, .assign_tag));
        try std.testing.expectEqual(3, try program.count(caller, .ret));
        try way.expectPayloads(&program, caller, payload);
    }
}

test "branches that share a jump each return on their own where a read gives its exit the payload" {
    var program = try TestProgram.init();
    defer program.deinit();
    const way = try SharedWayOut.init(&program);
    const payload = try program.local(program.list);
    const exit = try program.tag(way.failed, payload, try program.ret(way.failed));
    const failing = try program.alias(payload, way.items, try program.jump(0));
    const body = try way.body(&program, failing, failing);
    const caller = try way.finish(&program, try program.join(0, &.{payload}, exit, body));
    try std.testing.expectEqual(1, try program.count(caller, .jump));
    try std.testing.expectEqual(2, try program.count(caller, .assign_tag));
    try way.expectPayloads(&program, caller, payload);
}

test "a shared jump stays shared where its exit reads what was made before it" {
    var program = try TestProgram.init();
    defer program.deinit();
    const way = try SharedWayOut.init(&program);
    const named = try program.local(program.list);
    const exit = try program.tag(way.failed, named, try program.ret(way.failed));
    const failing = try program.alias(named, way.items, try program.jump(0));
    const body = try way.body(&program, failing, failing);
    const caller = try way.finish(&program, try program.join(0, &.{}, exit, body));
    try std.testing.expectEqual(1, try program.count(caller, .jump));
    try std.testing.expectEqual(1, try program.count(caller, .assign_tag));
}

test "a switch whose branches shared a way out keeps its continuation" {
    var program = try TestProgram.init();
    defer program.deinit();
    const way = try SharedWayOut.init(&program);
    const failing = try program.tag(way.failed, null, try program.ret(way.failed));
    const start = try way.body(&program, failing, failing);
    program.store.getCFStmtPtr(start).switch_stmt.continuation = failing;
    const caller = try way.finish(&program, start);
    try std.testing.expectEqual(@as(?CFStmtId, failing), program.store.getCFStmt(start).switch_stmt.continuation);
    try std.testing.expectEqual(2, try program.count(caller, .assign_tag));
}

test "outcomes that come to one return each get their own" {
    // `match call(items, fails) { Ok(x) => Ok(x), Err(_) => Err(..) }`, whose
    // arms write one local and go on to one return, or to one jump to a return.
    for ([_]bool{ false, true }) |jumps| for ([_]bool{ false, true }) |one_outcome| {
        var program = try TestProgram.init();
        defer program.deinit();
        const helper = try program.fallible(program.list);
        const items = try program.local(program.list);
        const fails = try program.local(.u64);
        const result = if (one_outcome) try program.record(&.{program.list}) else helper.result;
        const called = try program.local(helper.result);
        const made = try program.local(result);
        const changed = try program.local(program.list);
        const returns = try program.ret(made);
        const end = if (jumps) try program.jump(0) else returns;
        const succeeded = if (one_outcome) try program.build(made, &.{changed}, end) else try program.tag(made, changed, end);
        const failed = if (one_outcome) try program.build(made, &.{items}, end) else try program.tag(made, null, end);
        const matched = try program.match(called, try program.payload(changed, called, succeeded), failed);
        const calls = try program.call(called, helper.proc, &.{ items, fails }, matched);
        const caller = try program.proc(&.{ items, fails }, if (jumps) try program.join(0, &.{}, returns, calls) else calls, result);
        try run(std.testing.allocator, &program.store, &program.layouts);
        const ends = try program.count(caller, if (jumps) .jump else .ret);
        try std.testing.expectEqual(@as(usize, if (one_outcome) 1 else 2), ends);
    };
}
