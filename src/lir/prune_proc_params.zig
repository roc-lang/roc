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
//! This pass runs once over the whole program right after reachable-procedure
//! compaction and before ARC. A procedure's parameters may change only when
//! the procedure is entered by nothing but direct calls in this program's
//! bodies (`ReachableProcs.runReportingEntered`) and its signature is this
//! program's to choose (`mayChangeParams`). Compaction also reports every
//! direct call of such a procedure with the procedure making it
//! (`CallSites`). When no procedure qualifies, as in a specialized dev build,
//! where every procedure is stable, the pass reads nothing.
//!
//! The pass examines only the bodies of procedures whose parameters may
//! change, then the bodies of the callers of the ones that lose a parameter.
//! Liveness is solved over the examined statements. A read makes its local
//! live unless the reader is a pure definition (`pureNext`) of a local with no
//! other examined definition, which makes it live only once that definition's
//! target is, or a direct call of a procedure whose parameters may change,
//! which makes it live only once the parameter at that position is. A live
//! parameter makes the argument every call passes at its position live. A
//! parameter something defines (a self-tail-call join that reuses it), or
//! names as an erased-call marker, is live, and so is every dynamic
//! local's metadata (`DynMetadata.noteBeforeArc`). The
//! callers of every procedure that loses a parameter are examined too, until
//! the examined bodies settle. Then every parameter that is not live is
//! removed, together with each call's argument at its position, and every examined
//! pure definition whose target is not live is deleted: among them the ones
//! that fed only a removed argument, or read a removed parameter.

const std = @import("std");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");
const DynMetadata = @import("DynMetadata.zig");
const PruneJoinParams = @import("prune_join_params.zig");

const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;
const pureNext = PruneJoinParams.pureNext;

/// One direct call of a procedure whose parameters may change.
pub const CallSite = struct {
    callee: LirProcSpecId,
    caller: LirProcSpecId,
    stmt: CFStmtId,
};

/// Every direct call of each procedure whose parameters may change, grouped
/// by callee.
pub const CallSites = struct {
    sites: []CallSite = &.{},
    /// Each procedure's range of `sites`; empty when no procedure qualifies.
    start: []u32 = &.{},

    pub const empty: CallSites = .{};

    /// Group `sites` by callee. Takes ownership of `sites`.
    pub fn init(allocator: Allocator, proc_count: usize, sites: []CallSite) Allocator.Error!CallSites {
        errdefer allocator.free(sites);
        const start = try allocator.alloc(u32, proc_count + 1);
        errdefer allocator.free(start);
        @memset(start, 0);
        for (sites) |site| start[@backingInt(site.callee) + 1] += 1;
        for (1..proc_count + 1) |index| start[index] += start[index - 1];
        const grouped = try allocator.alloc(CallSite, sites.len);
        const cursor = try allocator.dupe(u32, start[0..proc_count]);
        defer allocator.free(cursor);
        for (sites) |site| {
            const callee = @backingInt(site.callee);
            grouped[cursor[callee]] = site;
            cursor[callee] += 1;
        }
        allocator.free(sites);
        return .{ .sites = grouped, .start = start };
    }

    pub fn deinit(self: *CallSites, allocator: Allocator) void {
        allocator.free(self.sites);
        allocator.free(self.start);
    }

    fn of(self: *const CallSites, callee: usize) []const CallSite {
        if (self.start.len == 0) return &.{};
        return self.sites[self.start[callee]..self.start[callee + 1]];
    }
};

/// Whether a direct call of `proc` is a call `CallSites` records: `proc`'s
/// signature is this program's to choose and it has a parameter to lose.
/// The caller decides separately that only direct calls enter it.
pub fn isCandidate(proc: *const LIR.LirProcSpec) bool {
    return proc.args.len != 0 and mayChangeParams(proc);
}

/// Remove the unread parameters of the procedures `entered` leaves unmarked,
/// finding their calls by walking every body. `entered` is indexed by
/// procedure id. `guarded_reads` holds the static data slots whose reads can
/// fail (see `ProcPasses.runSegmentTimed`); a read of one is never deleted.
pub fn run(
    allocator: Allocator,
    store: *LirStore,
    entered: *const std.bit_set.DynamicBitSetUnmanaged,
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!void {
    var sites = std.ArrayList(CallSite).empty;
    errdefer sites.deinit(allocator);
    var scratch = BodyClone.AnalysisScratch.init(allocator);
    defer scratch.deinit();
    for (0..store.procSpecCount()) |proc_index| {
        const caller: LirProcSpecId = @fromBackingInt(@intCast(proc_index));
        var walk = try startWalk(store, caller, &scratch) orelse continue;
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            if (stmt != .assign_call) continue;
            const callee = stmt.assign_call.proc;
            if (entered.isSet(@backingInt(callee)) or !isCandidate(store.getProcSpecImmediate(callee))) continue;
            try sites.append(allocator, .{ .callee = callee, .caller = caller, .stmt = stmt_id });
        }
    }
    var calls = try CallSites.init(allocator, store.procSpecCount(), try sites.toOwnedSlice(allocator));
    defer calls.deinit(allocator);
    try runWithCalls(allocator, store, entered, &calls, guarded_reads);
}

/// `run`, given every direct call of each candidate procedure.
pub fn runWithCalls(
    allocator: Allocator,
    store: *LirStore,
    entered: *const std.bit_set.DynamicBitSetUnmanaged,
    calls: *const CallSites,
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!void {
    var pass = Pass{ .allocator = allocator, .store = store, .guarded_reads = guarded_reads, .calls = calls };
    defer pass.deinit();
    if (!try pass.collectParams(entered)) return;
    for (0..store.procSpecCount()) |proc_index| {
        if (pass.changeable[proc_index] and store.getProcSpecImmediate(@fromBackingInt(@intCast(proc_index))).args.len != 0) {
            try pass.examine(@fromBackingInt(@intCast(proc_index)));
        }
    }
    // The callers of a procedure that loses a parameter lose the argument,
    // and with it possibly the definitions that fed it, so their bodies join
    // the examined ones. That only adds live locals, so the procedures that
    // lose a parameter only shrink, and the examined bodies settle.
    while (true) {
        try pass.solve();
        if (!try pass.decide()) return;
        const examined_before = pass.stmts.items.len;
        for (pass.pruned.items) |proc_index| {
            for (calls.of(proc_index)) |site| try pass.examine(site.caller);
        }
        if (pass.stmts.items.len == examined_before) break;
    }
    try pass.rewrite();
}

fn startWalk(store: *const LirStore, proc_id: LirProcSpecId, scratch: *BodyClone.AnalysisScratch) Allocator.Error!?BodyClone.ReachableStmts {
    const proc = store.getProcSpecImmediate(proc_id);
    const body = proc.body.get() orelse return null;
    var walk = try BodyClone.ReachableStmts.initWithScratch(store, body, scratch);
    errdefer walk.deinit();
    const join_points = store.getJoinPointSpan(proc.join_points);
    for (0..join_points.len) |index| try walk.work.append(walk.allocator, GuardedList.at(join_points, index).body);
    return walk;
}

/// One argument position of a procedure whose parameters may change, chained
/// to the next position the same local is the parameter of.
const Param = struct { proc: u32, position: u32, next: collections.OptionalU32 };

/// `Pass.defs` entry of a local no examined statement defines.
const no_def: u32 = std.math.maxInt(u32);
/// `Pass.defs` entry of a local defined more than once, or by a statement that
/// is not pure.
const other_def: u32 = std.math.maxInt(u32) - 1;

const Pass = struct {
    allocator: Allocator,
    store: *LirStore,
    guarded_reads: ?*const std.DynamicBitSetUnmanaged,
    calls: *const CallSites,
    scratch: ?BodyClone.AnalysisScratch = null,
    /// Procedures whose parameters may change.
    changeable: []bool = &.{},
    /// Procedures whose bodies are examined.
    examined: []bool = &.{},
    /// Examined statements, in examination order.
    stmts: std.ArrayList(CFStmtId) = .empty,
    /// Every argument position of procedures whose parameters may change.
    param_positions: std.ArrayList(Param) = .empty,
    /// Each parameter local's first entry in `param_positions`.
    params: collections.DenseMap(LocalId, u32) = undefined,
    /// Per local, the single examined pure statement defining it, `no_def`,
    /// or `other_def`.
    defs: []u32 = &.{},
    live: std.bit_set.DynamicBitSetUnmanaged = .{},
    work: std.ArrayList(LocalId) = .empty,
    /// Procedures that lose a parameter, and per procedure (indexed like
    /// `param_positions`), whether its parameter at each position stays.
    pruned: std.ArrayList(u32) = .empty,
    keeps: std.bit_set.DynamicBitSetUnmanaged = .{},

    fn deinit(self: *Pass) void {
        if (self.changeable.len != 0) self.params.deinit();
        if (self.scratch) |*scratch| scratch.deinit();
        self.param_positions.deinit(self.allocator);
        self.allocator.free(self.changeable);
        self.allocator.free(self.examined);
        self.stmts.deinit(self.allocator);
        self.allocator.free(self.defs);
        self.live.deinit(self.allocator);
        self.work.deinit(self.allocator);
        self.pruned.deinit(self.allocator);
        self.keeps.deinit(self.allocator);
    }

    /// Decide which procedures' parameters may change and index their
    /// parameters; report whether any may.
    fn collectParams(self: *Pass, entered: *const std.bit_set.DynamicBitSetUnmanaged) Allocator.Error!bool {
        const store = self.store;
        const proc_count = store.procSpecCount();
        var any = false;
        for (0..proc_count) |proc_index| {
            if (entered.isSet(proc_index)) continue;
            if (isCandidate(store.getProcSpecImmediate(@fromBackingInt(@intCast(proc_index))))) any = true;
        }
        if (!any) return false;

        self.changeable = try self.allocator.alloc(bool, proc_count);
        @memset(self.changeable, false);
        self.examined = try self.allocator.alloc(bool, proc_count);
        @memset(self.examined, false);
        self.scratch = BodyClone.AnalysisScratch.init(self.allocator);
        self.params = collections.DenseMap(LocalId, u32).init(self.allocator);
        self.live = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(self.allocator, store.localCount());
        self.defs = try self.allocator.alloc(u32, store.localCount());
        @memset(self.defs, no_def);
        for (0..proc_count) |proc_index| {
            if (entered.isSet(proc_index)) continue;
            const proc = store.getProcSpecImmediate(@fromBackingInt(@intCast(proc_index)));
            if (!mayChangeParams(proc)) continue;
            self.changeable[proc_index] = true;
            const args = store.getLocalSpan(proc.args);
            for (0..args.len) |position| {
                const arg = GuardedList.at(args, position);
                const entry = try self.params.getOrPut(arg);
                const next: collections.OptionalU32 = if (entry.found_existing) .some(entry.value_ptr.*) else .none;
                entry.value_ptr.* = @intCast(self.param_positions.items.len);
                try self.param_positions.append(self.allocator, .{ .proc = @intCast(proc_index), .position = @intCast(position), .next = next });
            }
            if (proc.erased_reuse_arg.get()) |marker| try self.markLive(marker);
            if (proc.erased_capture_arg.get()) |marker| try self.markLive(marker);
        }
        // A dynamic local's metadata is read wherever the local is, by
        // statements, ARC, and the backends, though no operand names it.
        var metadata: DynMetadata = .empty;
        defer metadata.deinit(self.allocator);
        for (0..store.localCount()) |index| try metadata.noteBeforeArc(self.allocator, store, @fromBackingInt(@intCast(index)));
        var read = metadata.locals.constKeyIterator();
        while (read.next()) |local| try self.markLive(local);
        return true;
    }

    /// Record the definitions of `proc_id`'s statements and seed liveness with
    /// every read that is live whatever the solution.
    fn examine(self: *Pass, proc_id: LirProcSpecId) Allocator.Error!void {
        const proc_index = @backingInt(proc_id);
        if (self.examined[proc_index]) return;
        self.examined[proc_index] = true;
        var walk = try startWalk(self.store, proc_id, &self.scratch.?) orelse return;
        defer walk.deinit();
        while (try walk.next()) |stmt_id| {
            try self.stmts.append(self.allocator, stmt_id);
            try self.note(stmt_id);
        }
    }

    fn note(self: *Pass, stmt_id: CFStmtId) Allocator.Error!void {
        const store = self.store;
        const stmt = store.getCFStmt(stmt_id);
        var defs: DefCollector = .{ .pass = self, .stmt = @backingInt(stmt_id) };
        try BodyClone.tryForEachStmtDef(store, stmt, &defs, DefCollector.note);
        if (stmt == .assign_call and self.changeable[@backingInt(stmt.assign_call.proc)]) {
            // Arguments past the explicit parameters (a dynamic result's
            // storage) are live.
            const explicit = store.getProcSpecImmediate(stmt.assign_call.proc).args.len;
            const call_args = store.getLocalSpan(stmt.assign_call.args);
            std.debug.assert(call_args.len >= explicit);
            for (explicit..call_args.len) |arg_index| try self.markLive(GuardedList.at(call_args, arg_index));
            return;
        }
        try BodyClone.tryForEachStmtDef(store, stmt, self, Pass.markIfParam);
        if (BodyClone.definedTarget(stmt)) |target| {
            if (self.defs[@backingInt(target)] == @backingInt(stmt_id)) return;
        }
        try BodyClone.tryForEachStmtRead(store, stmt, self, Pass.markLive);
        if (stmt == .join) {
            const extra = store.stmtRowOrDefault(stmt.join.extra);
            try self.markSpanLive(extra.retained);
            try self.markSpanLive(extra.maybe_uninitialized_params);
            try self.markSpanLive(extra.maybe_uninitialized_conditions);
        }
    }

    /// Propagate liveness from the seeded reads to every local a live local
    /// depends on.
    fn solve(self: *Pass) Allocator.Error!void {
        const store = self.store;
        while (self.work.pop()) |local| {
            const def = self.defs[@backingInt(local)];
            if (def != no_def and def != other_def) {
                try BodyClone.tryForEachStmtRead(store, store.getCFStmt(@fromBackingInt(def)), self, Pass.markLive);
            }
            var cursor: ?u32 = self.params.get(local);
            while (cursor) |index| : (cursor = self.param_positions.items[index].next.get()) {
                const param = self.param_positions.items[index];
                for (self.calls.of(param.proc)) |site| {
                    const call = store.getCFStmt(site.stmt).assign_call;
                    try self.markLive(GuardedList.at(store.getLocalSpan(call.args), param.position));
                }
            }
        }
    }

    /// Fix which parameters stay; report whether any procedure loses one.
    fn decide(self: *Pass) Allocator.Error!bool {
        const store = self.store;
        self.pruned.clearRetainingCapacity();
        self.keeps.deinit(self.allocator);
        self.keeps = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(self.allocator, self.param_positions.items.len);
        for (self.param_positions.items, 0..) |param, index| {
            const args = store.getLocalSpan(store.getProcSpecImmediate(@fromBackingInt(param.proc)).args);
            if (self.live.isSet(@backingInt(GuardedList.at(args, param.position)))) self.keeps.set(index);
        }
        var index: usize = 0;
        while (index < self.param_positions.items.len) {
            const proc = self.param_positions.items[index].proc;
            const arg_count = store.getProcSpecImmediate(@fromBackingInt(proc)).args.len;
            var all = true;
            for (index..index + arg_count) |position| all = all and self.keeps.isSet(position);
            if (!all) try self.pruned.append(self.allocator, proc);
            index += arg_count;
        }
        return self.pruned.items.len != 0;
    }

    /// Where a call's arguments are once `rewrite` removed the ones `keeps`
    /// leaves out, of a callee whose parameters start at `first`.
    const KeptArgs = struct {
        pass: *const Pass,
        first: usize,
        arg_count: usize,

        pub fn newPosition(self: KeptArgs, position: u32) ?u32 {
            if (position < self.arg_count and !self.pass.keeps.isSet(self.first + position)) return null;
            var kept: u32 = 0;
            for (0..position) |earlier| kept += @intFromBool(earlier >= self.arg_count or self.pass.keeps.isSet(self.first + earlier));
            return kept;
        }
    };

    /// Remove every parameter `decide` dropped and each call's argument at
    /// its position, then delete every examined pure definition whose target
    /// is not live.
    fn rewrite(self: *Pass) Allocator.Error!void {
        const store = self.store;
        var kept = std.ArrayList(LocalId).empty;
        defer kept.deinit(self.allocator);
        var call_kept = std.ArrayList(LocalId).empty;
        defer call_kept.deinit(self.allocator);

        var first: usize = 0;
        for (self.pruned.items) |proc_index| {
            const proc_id: LirProcSpecId = @fromBackingInt(proc_index);
            while (self.param_positions.items[first].proc != proc_index) first += 1;
            const args = store.getLocalSpan(store.getProcSpecImmediate(proc_id).args);
            const arg_count = args.len;
            kept.clearRetainingCapacity();
            for (0..arg_count) |position| {
                if (self.keeps.isSet(first + position)) try kept.append(self.allocator, GuardedList.at(args, position));
            }
            for (self.calls.of(proc_index)) |site| {
                const call_args = store.getLocalSpan(store.getCFStmt(site.stmt).assign_call.args);
                call_kept.clearRetainingCapacity();
                for (0..call_args.len) |index| {
                    if (index < arg_count and !self.keeps.isSet(first + index)) continue;
                    try call_kept.append(self.allocator, GuardedList.at(call_args, index));
                }
                const span = try store.addLocalSpan(call_kept.items);
                var extra = store.stmtRowOrDefault(store.getCFStmt(site.stmt).assign_call.extra);
                if (extra.param_slots.len != 0) {
                    extra.param_slots = try store.movePositionGroups(extra.param_slots, KeptArgs{ .pass = self, .first = first, .arg_count = arg_count });
                    const row = try store.addOptionalStmtRow(LIR.CallExtra, extra);
                    store.getCFStmtPtr(site.stmt).assign_call.extra = row;
                }
                store.getCFStmtPtr(site.stmt).assign_call.args = span;
            }
            const span = try store.addLocalSpan(kept.items);
            store.getProcSpecPtr(proc_id).args = span;
        }

        var deleted = Deleted.init(self.allocator);
        defer deleted.deinit();
        for (self.stmts.items) |stmt_id| {
            const stmt = store.getCFStmt(stmt_id);
            const target = BodyClone.definedTarget(stmt) orelse continue;
            if (self.defs[@backingInt(target)] != @backingInt(stmt_id) or self.live.isSet(@backingInt(target))) continue;
            try deleted.map.put(stmt_id, pureNext(stmt).?);
        }
        if (deleted.map.count() == 0) return;
        for (self.stmts.items) |stmt_id| {
            if (deleted.map.contains(stmt_id)) continue;
            BodyClone.redirectSuccessors(store, stmt_id, &deleted, Deleted.resolve);
        }
        for (self.examined, 0..) |was_examined, proc_index| {
            if (!was_examined) continue;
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

    /// A parameter something defines is live: the definition is a second
    /// source of its value.
    fn markIfParam(self: *Pass, local: LocalId) Allocator.Error!void {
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
    pass: *Pass,
    stmt: u32,

    /// A second definition makes the first one's reads live whatever the
    /// solution, since its target no longer names one value.
    fn note(self: *DefCollector, local: LocalId) Allocator.Error!void {
        const pass = self.pass;
        const def = &pass.defs[@backingInt(local)];
        if (def.* != no_def) {
            if (def.* != other_def and def.* != self.stmt) {
                const first = def.*;
                def.* = other_def;
                try BodyClone.tryForEachStmtRead(pass.store, pass.store.getCFStmt(@fromBackingInt(first)), pass, Pass.markLive);
            }
            def.* = other_def;
            return;
        }
        const stmt = pass.store.getCFStmt(@fromBackingInt(self.stmt));
        def.* = if (pureNext(stmt) != null and !PruneJoinParams.readCanFailIn(pass.guarded_reads, stmt)) self.stmt else other_def;
        // A local an earlier solve already made live has had its
        // definitions' reads propagated; this one joins them now.
        if (def.* == self.stmt and pass.live.isSet(@backingInt(local))) {
            try BodyClone.tryForEachStmtRead(pass.store, stmt, pass, Pass.markLive);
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

test "a definition examined after its target became live keeps what it reads" {
    var program = TestProgram.init();
    defer program.deinit();
    const store = &program.store;

    const unread = try program.local();
    const read = try program.local();
    const callee_ret = try store.addCFStmt(.{ .ret = .{ .value = read } }, .test_fixture);
    const callee = try program.proc(&.{ unread, read }, callee_ret);

    // `read` makes `passed` live before the caller, whose parameters stay,
    // is examined for losing an argument.
    const x = try program.local();
    const base = try program.local();
    const passed = try program.local();
    const result = try program.local();
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ x, passed }),
        .next = caller_ret,
    } }, .test_fixture);
    const passed_def = try store.addCFStmt(.{ .assign_ref = .{ .target = passed, .op = .local(base), .next = call } }, .test_fixture);
    const base_def = try store.addCFStmt(.{ .assign_ref = .{ .target = base, .op = .local(x), .next = passed_def } }, .test_fixture);
    const caller = try program.proc(&.{x}, base_def);

    try program.run(&.{caller});

    try program.expectArgs(store.getProcSpecImmediate(callee).args, &.{read});
    try program.expectArgs(store.getCFStmt(call).assign_call.args, &.{passed});
    try std.testing.expectEqual(base_def, store.getProcSpecImmediate(caller).body.get().?);
    try std.testing.expectEqual(passed_def, store.getCFStmt(base_def).assign_ref.next);
}

test "a call's slot records follow its arguments when a parameter goes" {
    var program = TestProgram.init();
    defer program.deinit();
    const store = &program.store;

    const unread = try program.local();
    const first_read = try program.local();
    const second_read = try program.local();
    const callee_ret = try store.addCFStmt(.{ .ret = .{ .value = second_read } }, .test_fixture);
    const read_first = try store.addCFStmt(.{ .debug = .{ .message = first_read, .next = callee_ret } }, .test_fixture);
    const callee = try program.proc(&.{ unread, first_read, second_read }, read_first);

    const x = try program.local();
    const result = try program.local();
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = callee,
        .args = try store.addLocalSpan(&.{ x, x, x }),
        .extra = try store.addOptionalStmtRow(LIR.CallExtra, .{
            .is_cold = true,
            .param_slots = try store.addU32Span(&.{ 0, 1, 7, 2, 2, 1, 0 }),
        }),
        .next = caller_ret,
    } }, .test_fixture);
    const caller = try program.proc(&.{x}, call);

    try program.run(&.{caller});

    try program.expectArgs(store.getProcSpecImmediate(callee).args, &.{ first_read, second_read });
    const extra = store.stmtRow(store.getCFStmt(call).assign_call.extra);
    try std.testing.expect(extra.is_cold);
    try std.testing.expectEqual(null, store.positionGroup(extra.param_slots, 0));
    const moved = store.getU32Span(store.positionGroup(extra.param_slots, 1).?);
    try std.testing.expectEqual(@as(usize, 2), moved.len);
    try std.testing.expectEqual(@as(u32, 1), GuardedList.at(moved, 0));
    try std.testing.expectEqual(@as(u32, 0), GuardedList.at(moved, 1));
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
