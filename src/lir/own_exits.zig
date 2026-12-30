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
//! keeps the join. Every other procedure keeps its shared exits.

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

/// Copy the shared exits of every procedure that passes on a value it built.
pub fn run(allocator: Allocator, store: *LirStore) Allocator.Error!void {
    var walks = BodyClone.AnalysisScratch.init(allocator);
    defer walks.deinit();
    var pass: Pass = .{
        .allocator = allocator,
        .store = store,
        .built = .init(allocator),
        .exits = .init(allocator),
        .writes = .init(allocator),
        .own = .init(allocator),
        .clones = .init(allocator),
    };
    defer pass.deinit();
    for (0..store.procSpecCount()) |proc_index| {
        const proc_id: LIR.LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        const body = BodyClone.rewritableProcBody(store, proc_id) orelse continue;
        try pass.runProc(proc_id, body, &walks);
    }
}

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    /// The records and tags the procedure builds out of other values.
    built: collections.DenseMap(LocalId, void),
    /// The joins of the procedure whose body is a small exit.
    exits: collections.DenseMap(LIR.JoinPointId, Exit),
    /// The jumps of the procedure, in the order the walk found them.
    jumps: std.ArrayList(CFStmtId) = .empty,
    /// By the statement after it, each write of a join parameter, or null where
    /// two writes come before one statement.
    writes: collections.DenseMap(CFStmtId, ?CFStmtId),
    /// The direct calls of the procedure.
    calls: std.ArrayList(CFStmtId) = .empty,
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
        jumps: u32 = 0,
    };

    fn deinit(self: *Pass) void {
        self.built.deinit();
        self.exits.deinit();
        self.jumps.deinit(self.allocator);
        self.writes.deinit();
        self.calls.deinit(self.allocator);
        self.own.deinit();
        self.clones.deinit();
        self.added.deinit(self.allocator);
        self.run_writes.deinit(self.allocator);
    }

    fn runProc(self: *Pass, proc_id: LIR.LirProcSpecId, body: CFStmtId, walks: *BodyClone.AnalysisScratch) Allocator.Error!void {
        const store = self.store;
        self.built.clearRetainingCapacity();
        self.exits.clearRetainingCapacity();
        self.jumps.clearRetainingCapacity();
        self.writes.clearRetainingCapacity();
        self.calls.clearRetainingCapacity();
        var reachable = try BodyClone.ReachableStmts.initWithScratch(store, body, walks);
        defer reachable.deinit();
        while (try reachable.next()) |stmt_id| switch (store.getCFStmtImmediate(stmt_id).*) {
            .assign_struct => |record| if (record.fields.len != 0) try self.built.put(record.target, {}),
            .assign_tag => |tag| if (tag.payload != null) try self.built.put(tag.target, {}),
            .assign_call => try self.calls.append(self.allocator, stmt_id),
            .set_local => |write| if (write.mode == .initialize_join_param) {
                const entry = try self.writes.getOrPut(write.next);
                entry.value_ptr.* = if (entry.found_existing) null else stmt_id;
            },
            .jump => try self.jumps.append(self.allocator, stmt_id),
            .join => |join| if (join.extra == .none and self.isExit(join.body)) {
                try self.exits.put(join.id, .{ .body = join.body, .params = join.params });
            },
            .assign_ref,
            .init_uninitialized,
            .assign_literal,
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
            .ret,
            .crash,
            => {},
        };
        if (self.exits.count() == 0 or self.jumps.items.len < 2 or !self.passesBuiltValue()) return;

        self.added.clearRetainingCapacity();
        for (self.jumps.items) |jump| {
            const exit = self.exits.getPtr(store.getCFStmtImmediate(jump).jump.target) orelse continue;
            exit.jumps += 1;
            if (exit.jumps == 1) continue;
            try self.copyExit(jump, exit.*);
        }
        try BodyClone.addFrameLocals(self.allocator, store, proc_id, self.added.items);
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
        // A lone return already hands back at each jump to it.
        if (self.store.getCFStmtImmediate(start).* == .ret) return false;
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

    /// Put a copy of `exit` in the place of `jump`. The writes of its
    /// parameters that lead to the jump name the copy's own locals instead.
    fn copyExit(self: *Pass, jump: CFStmtId, exit: Exit) Allocator.Error!void {
        const store = self.store;
        self.own.clearRetainingCapacity();
        self.run_writes.clearRetainingCapacity();
        const params = store.getLocalSpan(exit.params);
        for (0..params.len) |index| try self.own.put(GuardedList.at(params, index), {});
        var at = jump;
        while (self.run_writes.items.len < params.len) {
            const write = (self.writes.get(at) orelse return) orelse return;
            const assign = store.getCFStmtImmediate(write).set_local;
            if (!self.own.contains(assign.target) or self.own.contains(assign.value)) return;
            try self.run_writes.append(self.allocator, write);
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
            const assign = store.getCFStmt(write).set_local;
            const target = try cloner.mapLocal(assign.target);
            store.getCFStmtPtr(write).* = .{ .assign_ref = .{
                .target = target,
                .op = LIR.RefOp.local(assign.value),
                .next = assign.next,
            } };
        }
        try self.added.appendSlice(self.allocator, cloner.new_locals.items);
    }
};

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
        try run(std.testing.allocator, &program.store);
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
    try run(std.testing.allocator, &program.store);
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
    try run(std.testing.allocator, &program.store);
    try std.testing.expectEqual(2, try program.count(caller, .jump));
}
