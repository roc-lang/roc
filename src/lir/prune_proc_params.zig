//! Removes procedure parameters that nothing reads, with the arguments every
//! caller passes for them.
//!
//! An argument is a use of its value at the call. When a caller passes a value
//! to a procedure that never reads it, and the same value has a consuming use
//! earlier on the path (a `List.set` of a list whose record the call also
//! receives, field by field after SpecConstr split it), ARC must retain the
//! value for the call, and the consuming use sees a shared value it must copy.
//! Removing the parameter removes that use.
//!
//! This pass runs once over the whole program after reachable-procedure
//! compaction and before ARC. A procedure's parameters may change only when
//! the procedure is entered by nothing but direct calls in this program's
//! bodies (`ReachableProcs.runReportingEntered`) and its signature is this
//! program's to choose: it has a body, the Roc ABI, no hosted or erased-call
//! role, and is neither stable (`LIR.LirProcSpec.stable_signature`), exported,
//! a module worker, external, linked, nor a static initializer, and no other
//! procedure's body shares its statements.
//!
//! Liveness is solved over the locals of every body at once. A read makes its
//! local live unless the reader is a pure definition (`pureNext`) of a local
//! with no other definition, which makes it live only once that definition's
//! target is, or a direct call to a procedure whose parameters may change,
//! which makes it live only once the parameter at that position is. A live
//! parameter makes the argument every call passes at its position live. A
//! parameter something defines in its body (a self-tail-call join that reuses
//! it), or names as an erased-call marker, is live. Every remaining parameter
//! that is not live is removed together with each call's argument at its
//! position, and every procedure whose signature or calls changed loses its
//! pure definitions whose targets are not live, which are the ones that only
//! fed the removed arguments.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");
const PruneJoinParams = @import("prune_join_params.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;
const pureNext = PruneJoinParams.pureNext;

/// Remove the unread parameters of the procedures `entered` leaves unmarked.
/// `entered` is indexed by procedure id. `guarded_reads` holds the static data
/// slots whose reads can fail (see `ProcPasses.runSegmentTimed`); a read of
/// one is never deleted.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    entered: *const std.bit_set.DynamicBitSetUnmanaged,
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!void {
    var pass = try Pass.init(allocator, store, guarded_reads);
    defer pass.deinit();
    try pass.collect(entered);
    try pass.solve();
    try pass.rewrite();
}

/// One argument position of a procedure whose parameters may change.
const Param = struct { proc: u32, position: u32 };

/// A direct call of a procedure whose parameters may change.
const CallSite = struct { callee: u32, caller: u32, stmt: CFStmtId };

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
    /// Every body's reachable statements, grouped by procedure.
    stmts: std.ArrayList(CFStmtId) = .empty,
    /// Each procedure's range of `stmts`.
    stmt_start: []u32,
    /// The procedure that first reached each statement.
    stmt_owner: collections.DenseMap(CFStmtId, u32),
    /// Procedures whose body shares a statement with another body.
    shared: []bool,
    /// Procedures whose parameters may change.
    changeable: []bool,
    /// Each defined local's defining statement when it has exactly one
    /// definition and that statement is pure, else null.
    defs: collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)),
    /// The parameters of procedures whose parameters may change.
    params: collections.DenseMap(LocalId, Param),
    /// Calls of procedures whose parameters may change, grouped by callee
    /// once collection ends.
    calls: std.ArrayList(CallSite) = .empty,
    /// Each callee's range of `calls`.
    call_start: []u32,
    live: std.bit_set.DynamicBitSetUnmanaged,
    work: std.ArrayList(LocalId) = .empty,

    fn init(allocator: Allocator, store: *LirStore, guarded_reads: ?*const std.DynamicBitSetUnmanaged) Allocator.Error!Pass {
        const proc_count = store.procSpecCount();
        const stmt_start = try allocator.alloc(u32, proc_count + 1);
        errdefer allocator.free(stmt_start);
        const shared = try allocator.alloc(bool, proc_count);
        errdefer allocator.free(shared);
        @memset(shared, false);
        const changeable = try allocator.alloc(bool, proc_count);
        errdefer allocator.free(changeable);
        @memset(changeable, false);
        const call_start = try allocator.alloc(u32, proc_count + 1);
        errdefer allocator.free(call_start);
        var live = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, store.localCount());
        errdefer live.deinit(allocator);
        return .{
            .allocator = allocator,
            .store = store,
            .guarded_reads = guarded_reads,
            .stmt_start = stmt_start,
            .stmt_owner = collections.DenseMap(CFStmtId, u32).init(allocator),
            .shared = shared,
            .changeable = changeable,
            .defs = collections.DenseMap(LocalId, collections.OptionalId(CFStmtId)).init(allocator),
            .params = collections.DenseMap(LocalId, Param).init(allocator),
            .call_start = call_start,
            .live = live,
        };
    }

    fn deinit(self: *Pass) void {
        self.stmts.deinit(self.allocator);
        self.allocator.free(self.stmt_start);
        self.stmt_owner.deinit();
        self.allocator.free(self.shared);
        self.allocator.free(self.changeable);
        self.defs.deinit();
        self.params.deinit();
        self.calls.deinit(self.allocator);
        self.allocator.free(self.call_start);
        self.live.deinit(self.allocator);
        self.work.deinit(self.allocator);
    }

    fn procStmts(self: *const Pass, proc: usize) []const CFStmtId {
        return self.stmts.items[self.stmt_start[proc]..self.stmt_start[proc + 1]];
    }

    fn procCalls(self: *const Pass, callee: usize) []const CallSite {
        return self.calls.items[self.call_start[callee]..self.call_start[callee + 1]];
    }

    /// Walk every body, decide which procedures' parameters may change, and
    /// seed liveness with every read that is live whatever the solution.
    fn collect(self: *Pass, entered: *const std.bit_set.DynamicBitSetUnmanaged) Allocator.Error!void {
        const store = self.store;
        const proc_count = store.procSpecCount();
        var scratch = BodyClone.AnalysisScratch.init(self.allocator);
        defer scratch.deinit();
        for (0..proc_count) |proc_index| {
            self.stmt_start[proc_index] = @intCast(self.stmts.items.len);
            const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(proc_index)));
            const body = proc.body.get() orelse continue;
            var walk = try BodyClone.ReachableStmts.initWithScratch(store, body, &scratch);
            defer walk.deinit();
            const join_points = store.getJoinPointSpan(proc.join_points);
            for (0..join_points.len) |index| try walk.work.append(walk.allocator, GuardedList.at(join_points, index).body);
            while (try walk.next()) |stmt_id| {
                const owner = try self.stmt_owner.getOrPut(stmt_id);
                if (owner.found_existing) {
                    self.shared[owner.value_ptr.*] = true;
                    self.shared[proc_index] = true;
                    continue;
                }
                owner.value_ptr.* = @intCast(proc_index);
                try self.stmts.append(self.allocator, stmt_id);
            }
        }
        self.stmt_start[proc_count] = @intCast(self.stmts.items.len);

        for (self.stmts.items) |stmt_id| {
            var defs: DefCollector = .{ .pass = self, .stmt = stmt_id };
            try BodyClone.tryForEachStmtDef(store, store.getCFStmt(stmt_id), &defs, DefCollector.note);
        }

        for (0..proc_count) |proc_index| {
            const proc_id: LirProcSpecId = @fromBackingInt(@intCast(proc_index));
            const proc = store.getProcSpecImmediate(proc_id);
            if (entered.isSet(proc_index) or self.shared[proc_index] or !mayChangeParams(proc)) continue;
            self.changeable[proc_index] = true;
            const args = store.getLocalSpan(proc.args);
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                const entry = try self.params.getOrPut(arg);
                if (entry.found_existing) {
                    try self.markLive(arg);
                    continue;
                }
                entry.value_ptr.* = .{ .proc = @intCast(proc_index), .position = @intCast(position) };
            }
            if (proc.erased_reuse_arg.get()) |marker| try self.markLive(marker);
            if (proc.erased_capture_arg.get()) |marker| try self.markLive(marker);
        }

        for (0..proc_count) |proc_index| {
            for (self.procStmts(proc_index)) |stmt_id| {
                const stmt = store.getCFStmt(stmt_id);
                try BodyClone.tryForEachStmtDef(store, stmt, self, Pass.markIfParam);
                if (stmt == .assign_call and self.changeable[@backingInt(stmt.assign_call.proc)]) {
                    const callee = @backingInt(stmt.assign_call.proc);
                    const callee_args = store.getProcSpecImmediate(stmt.assign_call.proc).args;
                    const call_args = store.getLocalSpan(stmt.assign_call.args);
                    std.debug.assert(call_args.len >= callee_args.len);
                    // Arguments past the explicit parameters (a dynamic
                    // result's storage) are live.
                    for (callee_args.len..call_args.len) |index| try self.markLive(GuardedList.at(call_args, index));
                    try self.calls.append(self.allocator, .{ .callee = callee, .caller = @intCast(proc_index), .stmt = stmt_id });
                    continue;
                }
                if (!self.shared[proc_index]) {
                    if (BodyClone.definedTarget(stmt)) |target| {
                        if (self.pureDefinition(target) == stmt_id) continue;
                    }
                }
                try BodyClone.tryForEachStmtRead(store, stmt, self, Pass.markLive);
                if (stmt == .join) {
                    const extra = store.stmtRowOrDefault(stmt.join.extra);
                    try self.markSpanLive(extra.retained);
                    try self.markSpanLive(extra.maybe_uninitialized_params);
                    try self.markSpanLive(extra.maybe_uninitialized_conditions);
                }
            }
        }

        std.mem.sort(CallSite, self.calls.items, {}, struct {
            fn lessThan(_: void, a: CallSite, b: CallSite) bool {
                return a.callee < b.callee;
            }
        }.lessThan);
        var cursor: u32 = 0;
        for (0..proc_count + 1) |callee| {
            while (cursor < self.calls.items.len and self.calls.items[cursor].callee < callee) cursor += 1;
            self.call_start[callee] = cursor;
        }
    }

    /// Propagate liveness from the seeded reads to every local a live local
    /// depends on.
    fn solve(self: *Pass) Allocator.Error!void {
        const store = self.store;
        while (self.work.pop()) |local| {
            if (self.pureDefinition(local)) |def_id| {
                try BodyClone.tryForEachStmtRead(store, store.getCFStmt(def_id), self, Pass.markLive);
            }
            const param = self.params.get(local) orelse continue;
            for (self.procCalls(param.proc)) |site| {
                const call = store.getCFStmt(site.stmt).assign_call;
                try self.markLive(GuardedList.at(store.getLocalSpan(call.args), param.position));
            }
        }
    }

    /// Remove every parameter that is not live, each call's argument at its
    /// position, and the dead pure definitions of every procedure that
    /// changed.
    fn rewrite(self: *Pass) Allocator.Error!void {
        const store = self.store;
        const proc_count = store.procSpecCount();
        const changed = try self.allocator.alloc(bool, proc_count);
        defer self.allocator.free(changed);
        @memset(changed, false);
        var kept = std.ArrayList(LocalId).empty;
        defer kept.deinit(self.allocator);
        var call_kept = std.ArrayList(LocalId).empty;
        defer call_kept.deinit(self.allocator);

        for (0..proc_count) |proc_index| {
            if (!self.changeable[proc_index]) continue;
            const proc_id: LirProcSpecId = @fromBackingInt(@intCast(proc_index));
            const args = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
            const arg_count = args.len;
            kept.clearRetainingCapacity();
            for (0..arg_count) |position| {
                const arg = GuardedList.at(args, position);
                if (self.live.isSet(@backingInt(arg))) try kept.append(self.allocator, arg);
            }
            if (kept.items.len == arg_count) continue;
            changed[proc_index] = true;
            for (self.procCalls(proc_index)) |site| {
                changed[site.caller] = true;
                const call_args = store.getLocalSpan(store.getCFStmt(site.stmt).assign_call.args);
                call_kept.clearRetainingCapacity();
                const params = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
                for (0..call_args.len) |index| {
                    if (index < arg_count and !self.live.isSet(@backingInt(GuardedList.at(params, index)))) continue;
                    try call_kept.append(self.allocator, GuardedList.at(call_args, index));
                }
                const span = try store.addLocalSpan(call_kept.items);
                store.getCFStmtPtr(site.stmt).assign_call.args = span;
            }
            const span = try store.addLocalSpan(kept.items);
            store.getProcSpecPtr(proc_id).args = span;
        }

        var deleted = Deleted.init(self.allocator);
        defer deleted.deinit();
        for (0..proc_count) |proc_index| {
            if (!changed[proc_index] or self.shared[proc_index]) continue;
            deleted.map.clearRetainingCapacity();
            for (self.procStmts(proc_index)) |stmt_id| {
                const stmt = store.getCFStmt(stmt_id);
                const target = BodyClone.definedTarget(stmt) orelse continue;
                if (self.pureDefinition(target) != stmt_id or self.live.isSet(@backingInt(target))) continue;
                try deleted.map.put(stmt_id, pureNext(stmt).?);
            }
            if (deleted.map.count() == 0) continue;
            for (self.procStmts(proc_index)) |stmt_id| {
                if (deleted.map.contains(stmt_id)) continue;
                BodyClone.redirectSuccessors(store, stmt_id, &deleted, Deleted.resolve);
            }
            const proc_id: LirProcSpecId = @fromBackingInt(@intCast(proc_index));
            const proc = store.getProcSpecPtr(proc_id);
            proc.body = .some(deleted.resolve(proc.body.get().?));
            const join_points = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
            for (0..join_points.len) |index| {
                const join_point = GuardedList.atPtr(join_points, index);
                join_point.body = deleted.resolve(join_point.body);
            }
        }
    }

    /// The single pure statement defining `local`, if it has one.
    fn pureDefinition(self: *const Pass, local: LocalId) ?CFStmtId {
        return (self.defs.get(local) orelse return null).get();
    }

    fn markLive(self: *Pass, local: LocalId) Allocator.Error!void {
        const index = @backingInt(local);
        if (self.live.isSet(index)) return;
        self.live.set(index);
        try self.work.append(self.allocator, local);
    }

    fn markSpanLive(self: *Pass, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = self.store.getLocalSpan(span);
        for (0..locals.len) |index| try self.markLive(GuardedList.at(locals, index));
    }

    /// A parameter its own body defines is live: the definition is a second
    /// source of its value.
    fn markIfParam(self: *Pass, local: LocalId) Allocator.Error!void {
        if (self.params.contains(local)) try self.markLive(local);
    }
};

/// Whether this program chooses the procedure's signature, given that only
/// direct calls in its bodies enter it.
fn mayChangeParams(proc: *const LIR.LirProcSpec) bool {
    if (proc.body.get() == null) return false;
    if (proc.abi != .roc) return false;
    if (proc.hosted.get() != null) return false;
    if (proc.erased_call_args.get() != null) return false;
    return !proc.stable_signature and
        !proc.exported and
        !proc.module_worker and
        !proc.external and
        !proc.linked and
        !proc.is_static_initializer;
}

const DefCollector = struct {
    pass: *Pass,
    stmt: CFStmtId,

    fn note(self: *DefCollector, local: LocalId) Allocator.Error!void {
        const entry = try self.pass.defs.getOrPut(local);
        if (entry.found_existing) {
            entry.value_ptr.* = .none;
        } else {
            const stmt = self.pass.store.getCFStmt(self.stmt);
            entry.value_ptr.* = if (pureNext(stmt) != null and !PruneJoinParams.readCanFailIn(self.pass.guarded_reads, stmt)) .some(self.stmt) else .none;
        }
    }
};

/// Deleted definitions, each mapped to its successor.
const Deleted = struct {
    map: collections.DenseMap(CFStmtId, CFStmtId),

    fn init(allocator: Allocator) Deleted {
        return .{ .map = collections.DenseMap(CFStmtId, CFStmtId).init(allocator) };
    }

    fn deinit(self: *Deleted) void {
        self.map.deinit();
    }

    /// The first statement at or after `id` that is kept. Each deleted
    /// definition moves strictly forward along its `next` edge, so a run of
    /// them ends at a kept statement.
    fn resolve(self: *Deleted, id: CFStmtId) CFStmtId {
        var current = id;
        while (self.map.get(current)) |next| current = next;
        return current;
    }
};

const TestProgram = struct {
    store: LirStore,

    fn init() TestProgram {
        return .{ .store = LirStore.init(std.testing.allocator) };
    }

    fn deinit(self: *TestProgram) void {
        self.store.deinit();
    }

    fn local(self: *TestProgram) Allocator.Error!LocalId {
        return self.store.addLocal(.{ .layout_idx = .u64 });
    }

    fn proc(self: *TestProgram, args: []const LocalId, body: CFStmtId) Allocator.Error!LirProcSpecId {
        return self.store.addProcSpec(.{
            .name = self.store.freshSyntheticSymbol(),
            .identity = LIR.ProcIdentity.forTest(@intCast(self.store.procSpecCount())),
            .args = try self.store.addLocalSpan(args),
            .body = .some(body),
            .ret_layout = .u64,
        }, .none);
    }

    fn run(self: *TestProgram, entered_procs: []const LirProcSpecId) Allocator.Error!void {
        var entered = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(std.testing.allocator, self.store.procSpecCount());
        defer entered.deinit(std.testing.allocator);
        for (entered_procs) |entered_proc| entered.set(@backingInt(entered_proc));
        try PruneProcParams.run(std.testing.allocator, &self.store, &entered, null);
    }

    fn expectArgs(self: *TestProgram, span: LIR.LocalSpan, expected: []const LocalId) !void {
        const actual = self.store.getLocalSpan(span);
        try std.testing.expectEqual(expected.len, actual.len);
        for (expected, 0..) |expected_local, index| try std.testing.expectEqual(expected_local, GuardedList.at(actual, index));
    }
};

const PruneProcParams = @This();

test "an unread parameter leaves its procedure and every call, with the alias that fed it" {
    var program = TestProgram.init();
    defer program.deinit();
    const store = &program.store;

    const unread = try program.local();
    const read = try program.local();
    const callee_ret = try store.addCFStmt(.{ .ret = .{ .value = read } }, .test_fixture);
    const callee = try program.proc(&.{ unread, read }, callee_ret);

    const x = try program.local();
    const y = try program.local();
    const alias = try program.local();
    const result = try program.local();
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ alias, y }),
        .next = caller_ret,
    } }, .test_fixture);
    const alias_def = try store.addCFStmt(.{ .assign_ref = .{ .target = alias, .op = .local(x), .next = call } }, .test_fixture);
    const caller = try program.proc(&.{ x, y }, alias_def);

    try program.run(&.{caller});

    try program.expectArgs(store.getProcSpecImmediate(callee).args, &.{read});
    try program.expectArgs(store.getCFStmt(call).assign_call.args, &.{y});
    try program.expectArgs(store.getProcSpecImmediate(caller).args, &.{ x, y });
    try std.testing.expectEqual(call, store.getProcSpecImmediate(caller).body.get().?);
}

test "a parameter read only by its own recursive call is unread" {
    var program = TestProgram.init();
    defer program.deinit();
    const store = &program.store;

    const passed_along = try program.local();
    const kept = try program.local();
    const inner = try program.local();
    const recursive_ret = try store.addCFStmt(.{ .ret = .{ .value = kept } }, .test_fixture);
    const recursive_call = try store.addCFStmt(.{ .assign_call = .{
        .target = inner,
        .proc = @fromBackingInt(0),
        .args = try store.addLocalSpan(&.{ passed_along, kept }),
        .next = recursive_ret,
    } }, .test_fixture);
    const recursive = try program.proc(&.{ passed_along, kept }, recursive_call);
    try std.testing.expectEqual(@as(u32, 0), @backingInt(recursive));

    const x = try program.local();
    const result = try program.local();
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = recursive,
        .args = try store.addLocalSpan(&.{ x, x }),
        .next = caller_ret,
    } }, .test_fixture);
    const caller = try program.proc(&.{x}, call);

    try program.run(&.{caller});

    try program.expectArgs(store.getProcSpecImmediate(recursive).args, &.{kept});
    try program.expectArgs(store.getCFStmt(recursive_call).assign_call.args, &.{kept});
    try program.expectArgs(store.getCFStmt(call).assign_call.args, &.{x});
}

test "a procedure something other than a direct call enters keeps its parameters" {
    var program = TestProgram.init();
    defer program.deinit();
    const store = &program.store;

    const unread = try program.local();
    const read = try program.local();
    const callee_ret = try store.addCFStmt(.{ .ret = .{ .value = read } }, .test_fixture);
    const callee = try program.proc(&.{ unread, read }, callee_ret);

    const x = try program.local();
    const result = try program.local();
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ x, x }),
        .next = caller_ret,
    } }, .test_fixture);
    const caller = try program.proc(&.{x}, call);

    try program.run(&.{ caller, callee });

    try program.expectArgs(store.getProcSpecImmediate(callee).args, &.{ unread, read });
    try program.expectArgs(store.getCFStmt(call).assign_call.args, &.{ x, x });
}

test "a stable procedure keeps its parameters" {
    var program = TestProgram.init();
    defer program.deinit();
    const store = &program.store;

    const unread = try program.local();
    const read = try program.local();
    const callee_ret = try store.addCFStmt(.{ .ret = .{ .value = read } }, .test_fixture);
    const callee = try program.proc(&.{ unread, read }, callee_ret);
    store.getProcSpecPtr(callee).stable_signature = true;

    const x = try program.local();
    const result = try program.local();
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ x, x }),
        .next = caller_ret,
    } }, .test_fixture);
    const caller = try program.proc(&.{x}, call);

    try program.run(&.{caller});

    try program.expectArgs(store.getProcSpecImmediate(callee).args, &.{ unread, read });
    try program.expectArgs(store.getCFStmt(call).assign_call.args, &.{ x, x });
}

test {
    std.testing.refAllDecls(@This());
}
