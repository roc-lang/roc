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
//! The work rides on reachable-procedure compaction, before ARC, and adds no
//! walk of its own. A procedure's parameters may change only when the
//! procedure is entered by nothing but direct calls in this program's bodies
//! and its signature is this program's to choose (`mayChangeParams`).
//! Compaction knows which procedures those are once it has marked every
//! reachable procedure, and its walk that remaps every reachable statement
//! hands each one to a `Collector`. When no procedure qualifies, as in a dev
//! build, where every procedure is stable, nothing is collected.
//!
//! Liveness is solved over every local at once. A read makes its local live
//! unless the reader is a pure definition (`pureNext`) of a local with no
//! other definition, which makes it live only once that definition's target
//! is, or a direct call of a procedure whose parameters may change, which
//! makes it live only once the parameter at that position is. A live
//! parameter makes the argument every call passes at its position live. A
//! parameter something defines (a self-tail-call join that reuses it), or
//! names as an erased-call marker, is live, and so is every local another
//! local's metadata names (`PruneJoinParams.tryForEachMetadataLocal`). When
//! some parameter is not live, every such parameter is removed together with
//! each call's argument at its position, and every pure definition whose
//! target is not live is deleted: among them the ones that fed only a removed
//! argument, or read a removed parameter.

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

/// Remove the unread parameters of the procedures `entered` leaves unmarked,
/// over a store whose every statement is reachable. `entered` is indexed by
/// procedure id. `guarded_reads` holds the static data slots whose reads can
/// fail (see `ProcPasses.runSegmentTimed`); a read of one is never deleted.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    entered: *const std.bit_set.DynamicBitSetUnmanaged,
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!void {
    const proc_count = store.procSpecCount();
    var collector = Collector{ .allocator = allocator };
    defer collector.deinit();
    for (0..proc_count) |index| {
        if (!entered.isSet(index) and isCandidate(store.getProcSpecImmediate(@fromBackingInt(@intCast(index))))) break;
    } else return;
    try collector.begin(store, proc_count);
    for (0..proc_count) |index| {
        if (entered.isSet(index)) continue;
        const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(index)));
        if (mayChangeParams(proc)) try collector.addChangeable(store, @fromBackingInt(@intCast(index)), proc);
    }
    var successors = std.ArrayList(CFStmtId).empty;
    defer successors.deinit(allocator);
    for (0..store.cfStmtCount()) |index| {
        const stmt_id: CFStmtId = @fromBackingInt(@intCast(index));
        successors.clearRetainingCapacity();
        try BodyClone.appendSuccessors(store, &successors, stmt_id, allocator);
        try collector.note(store, stmt_id, stmt_id, Collector.anyPure(store, successors.items));
    }
    try collector.finish(store, guarded_reads);
}

/// Whether `proc` is a procedure whose parameters may change and that has
/// one to lose. The caller decides separately that only direct calls enter
/// it.
pub fn isCandidate(proc: *const LIR.LirProcSpec) bool {
    return proc.args.len != 0 and mayChangeParams(proc);
}

/// One argument position of a procedure whose parameters may change, chained
/// to the next position the same local is the parameter of.
const Param = struct { proc: u32, position: u32, next: collections.OptionalU32 };

/// A direct call of a procedure whose parameters may change.
const Call = struct { callee: u32, stmt: CFStmtId };

/// `Collector.defs` entry of a local nothing defines.
const no_def: u32 = std.math.maxInt(u32);
/// `Collector.defs` entry of a local defined more than once, or by a
/// statement that is not pure.
const other_def: u32 = std.math.maxInt(u32) - 1;

/// Gathers, statement by statement, what pruning needs: every local's
/// definition, every call of a procedure whose parameters may change, and
/// the reads live whatever the solution. Statements are noted under two ids:
/// the id their contents are read by while noting (`walk`), and the id they
/// have once noting ends (`final`); `translate` moves recorded definitions
/// from the first to the second. Procedure ids are final throughout.
pub const Collector = struct {
    allocator: Allocator,
    /// Per final procedure id, whether its parameters may change, and its
    /// explicit parameter count.
    changeable: []bool = &.{},
    arg_counts: []u32 = &.{},
    /// Every argument position of procedures whose parameters may change.
    param_positions: std.ArrayList(Param) = .empty,
    /// Each parameter local's first entry in `param_positions`.
    params: collections.DenseMap(LocalId, u32) = undefined,
    /// Per local, the single pure statement defining it, `no_def`, or
    /// `other_def`.
    defs: []u32 = &.{},
    calls: std.ArrayList(Call) = .empty,
    /// Statements with a pure statement among their successors.
    pure_preds: std.ArrayList(CFStmtId) = .empty,
    live: std.bit_set.DynamicBitSetUnmanaged = .{},
    work: std.ArrayList(LocalId) = .empty,
    /// The store noting reads, for a definition that turns out not to be
    /// the only one.
    store: ?*const LirStore = null,

    pub fn active(self: *const Collector) bool {
        return self.changeable.len != 0;
    }

    pub fn deinit(self: *Collector) void {
        if (self.active()) self.params.deinit();
        self.param_positions.deinit(self.allocator);
        self.allocator.free(self.changeable);
        self.allocator.free(self.arg_counts);
        self.allocator.free(self.defs);
        self.calls.deinit(self.allocator);
        self.pure_preds.deinit(self.allocator);
        self.live.deinit(self.allocator);
        self.work.deinit(self.allocator);
    }

    /// Start collecting for a program of `proc_count` procedures.
    pub fn begin(self: *Collector, store: *const LirStore, proc_count: usize) Allocator.Error!void {
        self.store = store;
        self.changeable = try self.allocator.alloc(bool, proc_count);
        @memset(self.changeable, false);
        self.arg_counts = try self.allocator.alloc(u32, proc_count);
        @memset(self.arg_counts, 0);
        self.params = collections.DenseMap(LocalId, u32).init(self.allocator);
        self.live = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(self.allocator, store.localCount());
        self.defs = try self.allocator.alloc(u32, store.localCount());
        @memset(self.defs, no_def);
    }

    /// Record that the procedure with final id `proc_id` may change its
    /// parameters.
    pub fn addChangeable(self: *Collector, store: *const LirStore, proc_id: LirProcSpecId, proc: *const LIR.LirProcSpec) Allocator.Error!void {
        const proc_index = @backingInt(proc_id);
        self.changeable[proc_index] = true;
        const args = store.getLocalSpan(proc.args);
        self.arg_counts[proc_index] = @intCast(args.len);
        for (0..args.len) |position| {
            const arg = GuardedList.at(args, position);
            const entry = try self.params.getOrPut(arg);
            const next: collections.OptionalU32 = if (entry.found_existing) .some(entry.value_ptr.*) else .none;
            entry.value_ptr.* = @intCast(self.param_positions.items.len);
            try self.param_positions.append(self.allocator, .{ .proc = proc_index, .position = @intCast(position), .next = next });
        }
        if (proc.erased_reuse_arg.get()) |marker| try self.markLive(marker);
        if (proc.erased_capture_arg.get()) |marker| try self.markLive(marker);
    }

    /// Whether any of `successors` is a pure statement.
    pub fn anyPure(store: *const LirStore, successors: []const CFStmtId) bool {
        for (successors) |successor| {
            if (pureNext(store.getCFStmt(successor)) != null) return true;
        }
        return false;
    }

    /// Note one reachable statement, whose contents name final procedure ids.
    pub fn note(self: *Collector, store: *const LirStore, walk: CFStmtId, final: CFStmtId, has_pure_successor: bool) Allocator.Error!void {
        const stmt = store.getCFStmt(walk);
        if (has_pure_successor) try self.pure_preds.append(self.allocator, final);
        var defs: DefCollector = .{ .collector = self, .stmt = @backingInt(walk) };
        try BodyClone.tryForEachStmtDef(store, stmt, &defs, DefCollector.note);
        if (stmt == .assign_call and self.changeable[@backingInt(stmt.assign_call.proc)]) {
            const callee = @backingInt(stmt.assign_call.proc);
            try self.calls.append(self.allocator, .{ .callee = callee, .stmt = final });
            // Arguments past the explicit parameters (a dynamic result's
            // storage) are live.
            const call_args = store.getLocalSpan(stmt.assign_call.args);
            std.debug.assert(call_args.len >= self.arg_counts[callee]);
            for (self.arg_counts[callee]..call_args.len) |arg_index| try self.markLive(GuardedList.at(call_args, arg_index));
            return;
        }
        try BodyClone.tryForEachStmtDef(store, stmt, self, Collector.markIfParam);
        if (BodyClone.definedTarget(stmt)) |target| {
            if (self.defs[@backingInt(target)] == @backingInt(walk)) return;
        }
        try BodyClone.tryForEachStmtRead(store, stmt, self, Collector.markLive);
        if (stmt == .join) {
            const extra = store.stmtRowOrDefault(stmt.join.extra);
            try self.markSpanLive(store, extra.retained);
            try self.markSpanLive(store, extra.maybe_uninitialized_params);
            try self.markSpanLive(store, extra.maybe_uninitialized_conditions);
        }
    }

    /// Move every recorded definition from its walk id to its final id.
    pub fn translate(self: *Collector, ctx: anytype, comptime final: fn (@TypeOf(ctx), CFStmtId) CFStmtId) void {
        for (self.defs) |*def| {
            if (def.* == no_def or def.* == other_def) continue;
            def.* = @backingInt(final(ctx, @fromBackingInt(def.*)));
        }
    }

    /// Solve and rewrite `store`, whose statements and procedures now have
    /// their final ids.
    pub fn finish(self: *Collector, store: *LirStore, guarded_reads: ?*const std.DynamicBitSetUnmanaged) Allocator.Error!void {
        if (!self.active()) return;
        self.store = store;
        // A definition by a read that can fail is not pure: its reads are
        // live, and it stays.
        if (guarded_reads != null) {
            for (self.defs) |*def| {
                if (def.* == no_def or def.* == other_def) continue;
                const stmt = store.getCFStmt(@fromBackingInt(def.*));
                if (!PruneJoinParams.readCanFailIn(guarded_reads, stmt)) continue;
                def.* = other_def;
                try BodyClone.tryForEachStmtRead(store, stmt, self, Collector.markLive);
            }
        }
        // A local's metadata names are read wherever the local is, by
        // statements, ARC, and the backends, though no operand names them.
        for (0..store.localCount()) |index| {
            try PruneJoinParams.tryForEachMetadataLocal(store, @fromBackingInt(@intCast(index)), self, Collector.markLive);
        }
        const proc_count = self.changeable.len;
        const call_start = try self.allocator.alloc(u32, proc_count + 1);
        defer self.allocator.free(call_start);
        @memset(call_start, 0);
        for (self.calls.items) |call| call_start[call.callee + 1] += 1;
        for (1..proc_count + 1) |index| call_start[index] += call_start[index - 1];
        const calls = try self.allocator.alloc(CFStmtId, self.calls.items.len);
        defer self.allocator.free(calls);
        {
            const cursor = try self.allocator.dupe(u32, call_start[0..proc_count]);
            defer self.allocator.free(cursor);
            for (self.calls.items) |call| {
                calls[cursor[call.callee]] = call.stmt;
                cursor[call.callee] += 1;
            }
        }
        const grouped: Grouped = .{ .calls = calls, .start = call_start };
        try self.solve(store, grouped);
        try self.rewrite(store, grouped);
    }

    const Grouped = struct {
        calls: []const CFStmtId,
        start: []const u32,

        fn of(self: Grouped, callee: usize) []const CFStmtId {
            return self.calls[self.start[callee]..self.start[callee + 1]];
        }
    };

    fn solve(self: *Collector, store: *const LirStore, grouped: Grouped) Allocator.Error!void {
        while (self.work.pop()) |local| {
            const def = self.defs[@backingInt(local)];
            if (def != no_def and def != other_def) {
                try BodyClone.tryForEachStmtRead(store, store.getCFStmt(@fromBackingInt(def)), self, Collector.markLive);
            }
            var cursor: ?u32 = self.params.get(local);
            while (cursor) |index| : (cursor = self.param_positions.items[index].next.get()) {
                const param = self.param_positions.items[index];
                for (grouped.of(param.proc)) |call_id| {
                    const call = store.getCFStmt(call_id).assign_call;
                    try self.markLive(GuardedList.at(store.getLocalSpan(call.args), param.position));
                }
            }
        }
    }

    fn rewrite(self: *Collector, store: *LirStore, grouped: Grouped) Allocator.Error!void {
        const proc_count = self.changeable.len;
        var kept = std.ArrayList(LocalId).empty;
        defer kept.deinit(self.allocator);
        var call_kept = std.ArrayList(LocalId).empty;
        defer call_kept.deinit(self.allocator);

        var pruned_any = false;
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
            pruned_any = true;
            for (grouped.of(proc_index)) |call_id| {
                const call_args = store.getLocalSpan(store.getCFStmt(call_id).assign_call.args);
                const params = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
                call_kept.clearRetainingCapacity();
                for (0..call_args.len) |index| {
                    if (index < arg_count and !self.live.isSet(@backingInt(GuardedList.at(params, index)))) continue;
                    try call_kept.append(self.allocator, GuardedList.at(call_args, index));
                }
                const span = try store.addLocalSpan(call_kept.items);
                store.getCFStmtPtr(call_id).assign_call.args = span;
            }
            const span = try store.addLocalSpan(kept.items);
            store.getProcSpecPtr(proc_id).args = span;
        }
        if (!pruned_any) return;

        var deleted = Deleted.init(self.allocator);
        defer deleted.deinit();
        for (self.defs, 0..) |def, local_index| {
            if (def == no_def or def == other_def or self.live.isSet(local_index)) continue;
            const stmt_id: CFStmtId = @fromBackingInt(def);
            try deleted.map.put(stmt_id, pureNext(store.getCFStmt(stmt_id)).?);
        }
        if (deleted.map.count() == 0) return;
        // Only a statement with a pure successor can lead to a deleted one.
        for (self.pure_preds.items) |stmt_id| {
            if (deleted.map.contains(stmt_id)) continue;
            BodyClone.redirectSuccessors(store, stmt_id, &deleted, Deleted.resolve);
        }
        for (0..store.procSpecCount()) |proc_index| {
            const proc_id: LirProcSpecId = @fromBackingInt(@intCast(proc_index));
            const proc = store.getProcSpecPtr(proc_id);
            const body = proc.body.get() orelse continue;
            proc.body = .some(deleted.resolve(body));
            const join_points = store.getJoinPointSpanMut(store.getProcSpecImmediate(proc_id).join_points);
            for (0..join_points.len) |index| {
                const join_point = GuardedList.atPtr(join_points, index);
                join_point.body = deleted.resolve(join_point.body);
            }
        }
    }

    fn markLive(self: *Collector, local: LocalId) Allocator.Error!void {
        const index = @backingInt(local);
        if (self.live.isSet(index)) return;
        self.live.set(index);
        try self.work.append(self.allocator, local);
    }

    fn markSpanLive(self: *Collector, store: *const LirStore, span: LIR.LocalSpan) Allocator.Error!void {
        const locals = store.getLocalSpan(span);
        for (0..locals.len) |index| try self.markLive(GuardedList.at(locals, index));
    }

    /// A parameter something defines is live: the definition is a second
    /// source of its value.
    fn markIfParam(self: *Collector, local: LocalId) Allocator.Error!void {
        if (self.params.contains(local)) try self.markLive(local);
    }
};

/// Whether this program chooses the procedure's signature, given that only
/// direct calls in its bodies enter it.
pub fn mayChangeParams(proc: *const LIR.LirProcSpec) bool {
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
    collector: *Collector,
    stmt: u32,

    /// A second definition makes the first one's reads live whatever the
    /// solution, since its target no longer names one value.
    fn note(self: *DefCollector, local: LocalId) Allocator.Error!void {
        const collector = self.collector;
        const store = collector.store.?;
        const def = &collector.defs[@backingInt(local)];
        if (def.* != no_def) {
            if (def.* != other_def and def.* != self.stmt) {
                const first = def.*;
                def.* = other_def;
                try BodyClone.tryForEachStmtRead(store, store.getCFStmt(@fromBackingInt(first)), collector, Collector.markLive);
            }
            def.* = other_def;
            return;
        }
        def.* = if (pureNext(store.getCFStmt(@fromBackingInt(self.stmt))) != null) self.stmt else other_def;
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

    fn expectArgs(self: *TestProgram, span: LIR.LocalSpan, expected: []const LocalId) error{TestExpectedEqual}!void {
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
    // The procedure about to be added calls itself.
    const recursive_id: LirProcSpecId = @fromBackingInt(@intCast(store.procSpecCount()));
    const recursive_ret = try store.addCFStmt(.{ .ret = .{ .value = kept } }, .test_fixture);
    const recursive_call = try store.addCFStmt(.{ .assign_call = .{
        .target = inner,
        .proc = recursive_id,
        .args = try store.addLocalSpan(&.{ passed_along, kept }),
        .next = recursive_ret,
    } }, .test_fixture);
    const recursive = try program.proc(&.{ passed_along, kept }, recursive_call);
    try std.testing.expectEqual(recursive_id, recursive);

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

test "a descriptor only a dynamic local's metadata names keeps its definition" {
    var program = TestProgram.init();
    defer program.deinit();
    const store = &program.store;

    const unread = try program.local();
    const read = try program.local();
    const callee_ret = try store.addCFStmt(.{ .ret = .{ .value = read } }, .test_fixture);
    const callee = try program.proc(&.{ unread, read }, callee_ret);

    // `desc` has no operand reader; only `dyn_local`'s metadata names it.
    const x = try program.local();
    const desc = try program.local();
    _ = try store.addLocal(.{ .layout_idx = .opaque_ptr, .dyn = .{ .desc = desc, .storage = .frame } });
    const result = try program.local();
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ x, x }),
        .next = caller_ret,
    } }, .test_fixture);
    const desc_def = try store.addCFStmt(.{ .assign_ref = .{ .target = desc, .op = .local(x), .next = call } }, .test_fixture);
    const caller = try program.proc(&.{x}, desc_def);

    try program.run(&.{caller});

    try program.expectArgs(store.getProcSpecImmediate(callee).args, &.{read});
    try std.testing.expectEqual(desc_def, store.getProcSpecImmediate(caller).body.get().?);
}

test "a local that is the parameter at two positions passes liveness to both" {
    var program = TestProgram.init();
    defer program.deinit();
    const store = &program.store;

    // `shared` is both parameters of `callee`, which reads it.
    const shared = try program.local();
    const callee_ret = try store.addCFStmt(.{ .ret = .{ .value = shared } }, .test_fixture);
    const callee = try program.proc(&.{ shared, shared }, callee_ret);

    const first = try program.local();
    const second = try program.local();
    const second_alias = try program.local();
    const result = try program.local();
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ first, second_alias }),
        .next = caller_ret,
    } }, .test_fixture);
    const alias_def = try store.addCFStmt(.{ .assign_ref = .{ .target = second_alias, .op = .local(second), .next = call } }, .test_fixture);
    const caller = try program.proc(&.{ first, second }, alias_def);

    try program.run(&.{caller});

    try program.expectArgs(store.getProcSpecImmediate(callee).args, &.{ shared, shared });
    try program.expectArgs(store.getCFStmt(call).assign_call.args, &.{ first, second_alias });
    try std.testing.expectEqual(alias_def, store.getProcSpecImmediate(caller).body.get().?);
}

test {
    std.testing.refAllDecls(@This());
}
