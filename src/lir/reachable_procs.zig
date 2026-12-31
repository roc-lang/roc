//! Compacts LIR proc specs to the set reachable from explicit LIR roots.
//!
//! This runs after structural LIR rewrites and before ARC insertion so ARC,
//! codegen, LirImage, and interpreters all see one dense proc-id space that
//! contains only procs demanded by roots, closed static initializers, and
//! explicit callable data.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirProgram = core.Program;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const BodyClone = @import("body_clone.zig");
const PruneProcParams = @import("prune_proc_params.zig");

/// Remove proc specs unreachable from roots, closed static initializers, and
/// explicit constant callable plans, then rewrite every retained proc reference
/// to the compact id space.
pub fn run(result: *LirProgram.Result) Allocator.Error!void {
    try compactProgram(result, null);
}

/// Compact a completed runtime program together with the explicit frozen
/// procedure and data-symbol references retained from compile-time execution.
pub fn runWithFrozen(result: *LirProgram.Result, frozen: *LirProgram.FrozenStaticData) Allocator.Error!void {
    try compactProgram(result, frozen);
}

/// What `runReportingEntered` reports, in the compact id space.
pub const Entered = struct {
    /// Every procedure something other than a direct call enters.
    entered: std.bit_set.DynamicBitSetUnmanaged,
    /// Every direct call of a procedure `entered` leaves unmarked that is a
    /// `PruneProcParams.isCandidate`.
    calls: PruneProcParams.CallSites,

    pub fn deinit(self: *Entered, allocator: Allocator) void {
        self.entered.deinit(allocator);
        self.calls.deinit(allocator);
    }
};

/// Compact the program as `runWithFrozen` does (as `run` does when
/// `frozen` is null), and report, in the compact id space, every procedure
/// something other than a direct call enters: a root, an exported or
/// compile-time procedure, a static initializer, and every procedure whose
/// address a statement, plan, or data value takes. Every other retained
/// procedure is entered only by `assign_call` statements of retained bodies,
/// and the walk that remaps those bodies records each such call of a
/// candidate for parameter pruning.
pub fn runReportingEntered(
    allocator: Allocator,
    result: *LirProgram.Result,
    frozen: ?*LirProgram.FrozenStaticData,
) Allocator.Error!Entered {
    var pass = try Pass.init(result, frozen);
    defer pass.deinit();
    pass.report_calls = true;
    try pass.run();
    var entered = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, result.store.procSpecCount());
    errdefer entered.deinit(allocator);
    for (pass.entered, 0..) |is_entered, old_index| {
        if (!is_entered) continue;
        const new = pass.old_to_new.get(old_index) orelse reachableProcInvariant("an entered procedure was not retained");
        entered.set(@backingInt(new));
    }
    if (pass.candidates.len == 0) return .{ .entered = entered, .calls = .empty };
    const sites = try allocator.dupe(PruneProcParams.CallSite, pass.call_sites.items);
    return .{ .entered = entered, .calls = try PruneProcParams.CallSites.init(allocator, result.store.procSpecCount(), sites) };
}

fn compactProgram(result: *LirProgram.Result, frozen: ?*LirProgram.FrozenStaticData) Allocator.Error!void {
    var pass = try Pass.init(result, frozen);
    defer pass.deinit();
    try pass.run();
}

/// Produce a code-generation demand list without changing any LIR ids, roots,
/// bodies, or frozen data. The image eagerly resolves every materialized
/// callable relocation, so each such declaration is an explicit code root too.
pub fn collectProcDemand(
    allocator: Allocator,
    result: *LirProgram.Result,
    roots: []const LIR.LirProcSpecId,
    materialized: []LirProgram.StaticDataExport,
) Allocator.Error![]LIR.LirProcSpecId {
    var frozen: LirProgram.FrozenStaticData = .{ .allocator = allocator, .exports = materialized };
    var pass = try Pass.init(result, &frozen);
    defer pass.deinit();
    for (roots) |root| try pass.markProc(root);
    for (0..materialized.len) |index| try pass.markFrozenExport(@fromBackingInt(@intCast(index)));
    try pass.drainProcQueue();
    var demanded = std.ArrayList(LIR.LirProcSpecId).empty;
    errdefer demanded.deinit(allocator);
    for (pass.reachable, 0..) |reachable, index| {
        if (reachable and !result.store.getProcSpecImmediate(@fromBackingInt(@intCast(index))).is_static_initializer)
            try demanded.append(allocator, @fromBackingInt(@intCast(index)));
    }
    return try demanded.toOwnedSlice(allocator);
}

const Pass = struct {
    result: *LirProgram.Result,
    frozen: ?*LirProgram.FrozenStaticData,
    reachable_exports: []bool,
    old_export_to_new: collections.OptionalIndexColumn(LirProgram.StaticDataSymbolId),
    static_data_exports: collections.OptionalIndexColumn(LirProgram.StaticDataSymbolId),
    store: *LirStore,
    allocator: Allocator,
    reachable: []bool,
    /// The procedures something other than a direct call reaches.
    entered: []bool,
    old_to_new: collections.OptionalIndexColumn(LIR.LirProcSpecId),
    reachable_stmts: std.bit_set.DynamicBitSetUnmanaged,
    /// The compact id of each reachable statement; absent for the rest.
    old_stmt_to_new: collections.OptionalIndexColumn(LIR.CFStmtId),
    visited_stmts: std.bit_set.DynamicBitSetUnmanaged,
    visited_plans: []bool,
    reachable_static_data: []bool,
    old_static_data_to_new: collections.OptionalIndexColumn(LIR.StaticDataId),
    proc_queue: std.ArrayList(LIR.LirProcSpecId),
    static_data_queue: std.ArrayList(LIR.StaticDataId),
    export_queue: std.ArrayList(LirProgram.StaticDataSymbolId),
    plan_stack: std.ArrayList(LirProgram.ConstPlanId),
    stmt_stack: std.ArrayList(LIR.CFStmtId),
    /// Whether to record the direct calls of parameter-pruning candidates.
    report_calls: bool = false,
    /// Per compact procedure id, whether it is a candidate whose direct
    /// calls are recorded; empty when none is.
    candidates: []bool = &.{},
    call_sites: std.ArrayList(PruneProcParams.CallSite) = .empty,
    /// The compile-time values this program's own roots produce, which a
    /// program with completed values evaluates itself; built on first use.
    own_values: ?std.AutoHashMapUnmanaged(OwnValue, void) = null,

    const OwnValue = struct { module: [32]u8, tag: u8, index: u32 };

    fn ownValue(module: @import("check").CheckedModule.ModuleId, producer: LIR.ComptimeProducer) OwnValue {
        return switch (producer) {
            .checked => |id| .{ .module = module.bytes, .tag = 0, .index = @backingInt(id) },
            .literal => |id| .{ .module = module.bytes, .tag = 1, .index = @backingInt(id) },
        };
    }

    /// Whether one of this program's own roots produces `root`'s value.
    fn evaluatesItself(self: *Pass, module: @import("check").CheckedModule.ModuleId, producer: LIR.ComptimeProducer) Allocator.Error!bool {
        if (self.own_values == null) {
            var own = std.AutoHashMapUnmanaged(OwnValue, void).empty;
            errdefer own.deinit(self.allocator);
            for (self.result.const_roots.items) |root| {
                const id = root.request.compile_time_root.get() orelse continue;
                try own.put(self.allocator, ownValue(self.result.lowering_modules.items[@backingInt(root.owner)], .{ .checked = id }), {});
            }
            for (self.result.literal_roots.items) |root| try own.put(self.allocator, ownValue(root.module, .{ .literal = root.id }), {});
            self.own_values = own;
        }
        return self.own_values.?.contains(ownValue(module, producer));
    }

    fn init(result: *LirProgram.Result, frozen: ?*LirProgram.FrozenStaticData) Allocator.Error!Pass {
        const allocator = result.store.allocator;
        const proc_count = result.store.procSpecCount();
        const stmt_count = result.store.cfStmtCount();
        const plan_count = result.const_plans.items.len;
        const static_data_count = result.static_data_values.items.len;

        const reachable = try allocator.alloc(bool, proc_count);
        errdefer allocator.free(reachable);
        @memset(reachable, false);

        const entered = try allocator.alloc(bool, proc_count);
        errdefer allocator.free(entered);
        @memset(entered, false);

        var old_to_new = try collections.OptionalIndexColumn(LIR.LirProcSpecId).initFilled(allocator, proc_count);
        errdefer old_to_new.deinit(allocator);

        var visited_stmts = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, stmt_count);
        errdefer visited_stmts.deinit(allocator);

        var reachable_stmts = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, stmt_count);
        errdefer reachable_stmts.deinit(allocator);

        var old_stmt_to_new = try collections.OptionalIndexColumn(LIR.CFStmtId).initFilled(allocator, stmt_count);
        errdefer old_stmt_to_new.deinit(allocator);

        const visited_plans = try allocator.alloc(bool, plan_count);
        errdefer allocator.free(visited_plans);
        @memset(visited_plans, false);

        const reachable_static_data = try allocator.alloc(bool, static_data_count);
        errdefer allocator.free(reachable_static_data);
        @memset(reachable_static_data, false);

        var old_static_data_to_new = try collections.OptionalIndexColumn(LIR.StaticDataId).initFilled(allocator, static_data_count);
        errdefer old_static_data_to_new.deinit(allocator);

        const export_count = if (frozen) |data| data.exports.len else 0;
        const reachable_exports = try allocator.alloc(bool, export_count);
        errdefer allocator.free(reachable_exports);
        @memset(reachable_exports, false);
        var old_export_to_new = try collections.OptionalIndexColumn(LirProgram.StaticDataSymbolId).initFilled(allocator, export_count);
        errdefer old_export_to_new.deinit(allocator);
        var static_data_exports = try collections.OptionalIndexColumn(LirProgram.StaticDataSymbolId).initFilled(allocator, static_data_count);
        errdefer static_data_exports.deinit(allocator);
        if (frozen) |data| {
            for (data.exports, 0..) |item, index| {
                if (item.value_id) |value_id| {
                    const raw = @backingInt(value_id);
                    if (raw >= static_data_count or static_data_exports.get(raw) != null) reachableProcInvariant("frozen data slot identity is missing or duplicated");
                    static_data_exports.set(raw, @fromBackingInt(@intCast(index)));
                }
            }
        }

        return .{
            .result = result,
            .frozen = frozen,
            .reachable_exports = reachable_exports,
            .old_export_to_new = old_export_to_new,
            .static_data_exports = static_data_exports,
            .store = &result.store,
            .allocator = allocator,
            .reachable = reachable,
            .entered = entered,
            .old_to_new = old_to_new,
            .reachable_stmts = reachable_stmts,
            .old_stmt_to_new = old_stmt_to_new,
            .visited_stmts = visited_stmts,
            .visited_plans = visited_plans,
            .reachable_static_data = reachable_static_data,
            .old_static_data_to_new = old_static_data_to_new,
            .proc_queue = .empty,
            .static_data_queue = .empty,
            .export_queue = .empty,
            .plan_stack = .empty,
            .stmt_stack = .empty,
        };
    }

    fn deinit(self: *Pass) void {
        if (self.own_values) |*own| own.deinit(self.allocator);
        self.static_data_exports.deinit(self.allocator);
        self.old_export_to_new.deinit(self.allocator);
        self.allocator.free(self.reachable_exports);
        self.stmt_stack.deinit(self.allocator);
        self.allocator.free(self.candidates);
        self.call_sites.deinit(self.allocator);
        self.proc_queue.deinit(self.allocator);
        self.static_data_queue.deinit(self.allocator);
        self.export_queue.deinit(self.allocator);
        self.plan_stack.deinit(self.allocator);
        self.old_static_data_to_new.deinit(self.allocator);
        self.allocator.free(self.reachable_static_data);
        self.allocator.free(self.visited_plans);
        self.visited_stmts.deinit(self.allocator);
        self.old_stmt_to_new.deinit(self.allocator);
        self.reachable_stmts.deinit(self.allocator);
        self.old_to_new.deinit(self.allocator);
        self.allocator.free(self.entered);
        self.allocator.free(self.reachable);
    }

    fn run(self: *Pass) Allocator.Error!void {
        for (self.result.root_procs.items) |proc| {
            try self.markProc(proc);
        }
        for (self.result.exported_procs.items) |proc| {
            try self.markProc(proc);
        }
        for (self.result.const_roots.items) |root| {
            try self.markProc(root.proc);
            try self.markConstPlan(root.plan);
            if (root.stored) |stored| try self.markConstPlan(stored.plan);
            // The evaluation publishes into this slot, so the slot outlives
            // having no reader in this program.
            if (root.value_slot) |slot| try self.markStaticData(slot);
        }
        for (self.result.literal_roots.items) |root| {
            try self.markProc(root.proc);
            try self.markConstPlan(root.plan);
            try self.markStaticData(root.value_slot);
        }
        for (self.result.requested_layouts.items) |request| {
            try self.markConstPlan(request.plan);
            if (request.initializer.get()) |initializer| try self.markProc(initializer);
        }
        if (self.frozen) |data| {
            for (data.exports, 0..) |item, index| {
                if (item.is_exported) try self.markFrozenExport(@fromBackingInt(@intCast(index)));
            }
        }

        try self.drainProcQueue();
        self.assignCompactProcIds();
        self.assignCompactStmtIds();
        self.assignCompactStaticDataIds();
        try self.remapReachableProcBodies();
        self.remapReachableProcStmtRefs();
        self.remapRootProcs();
        self.remapConstRoots();
        self.remapStaticDataInitializers();
        try self.remapFrozenExports();
        try self.remapErasedFns();
        self.remapComptimeSites();
        self.compactProcSpecs();
        try self.compactCFStmts();
        self.compactStaticDataValues();
        try self.verifyReachableProcRefs();
    }

    fn markProc(self: *Pass, proc: LIR.LirProcSpecId) Allocator.Error!void {
        const index = @backingInt(proc);
        if (index >= self.reachable.len) reachableProcInvariant("proc reference exceeds proc_specs len");
        self.entered[index] = true;
        try self.markCalled(proc);
    }

    /// Mark a procedure a direct call reaches.
    fn markCalled(self: *Pass, proc: LIR.LirProcSpecId) Allocator.Error!void {
        const index = @backingInt(proc);
        if (index >= self.reachable.len) reachableProcInvariant("proc reference exceeds proc_specs len");
        if (self.reachable[index]) return;
        self.reachable[index] = true;
        try self.proc_queue.append(self.allocator, proc);
    }

    fn drainProcQueue(self: *Pass) Allocator.Error!void {
        while (self.proc_queue.items.len != 0 or self.static_data_queue.items.len != 0) {
            while (self.proc_queue.pop()) |proc| try self.markProcBodyEdges(proc);
            try self.drainStaticDataQueue();
        }
    }

    fn markProcBodyEdges(self: *Pass, proc_id: LIR.LirProcSpecId) Allocator.Error!void {
        const proc = self.store.getProcSpecPtr(proc_id);
        if (proc.body.get()) |body| try self.stmt_stack.append(self.allocator, body);
        defer self.dropDeadJoinPoints(proc);

        while (self.stmt_stack.pop()) |stmt_id| {
            const stmt_index = @backingInt(stmt_id);
            if (stmt_index >= self.visited_stmts.bit_length) reachableProcInvariant("stmt reference exceeds cf_stmts len");
            if (self.visited_stmts.isSet(stmt_index)) continue;
            self.visited_stmts.set(stmt_index);
            self.reachable_stmts.set(stmt_index);

            const stmt = self.store.getCFStmt(stmt_id);
            const refs = stmtRefs(self.store, stmt);
            for (refs.procs) |callee| {
                const id = callee orelse continue;
                if (stmt == .assign_call) try self.markCalled(id) else try self.markProc(id);
            }
            if (refs.static_data) |id| try self.markStaticData(id);
            try BodyClone.appendSuccessors(self.store, &self.stmt_stack, stmt_id, self.allocator);
        }
    }

    /// Take the joins that an earlier rewrite left behind, whose bodies `proc`
    /// no longer reaches, out of its inventory. A call in one is never made.
    fn dropDeadJoinPoints(self: *Pass, proc: *LIR.LirProcSpec) void {
        const join_points = self.store.getJoinPointSpanMut(proc.join_points);
        var kept: u32 = 0;
        for (0..join_points.len) |index| {
            const join_point = GuardedList.at(join_points, index);
            if (!self.visited_stmts.isSet(@backingInt(join_point.body))) continue;
            GuardedList.atPtr(join_points, kept).* = join_point;
            kept += 1;
        }
        proc.join_points.len = kept;
    }

    /// Marks every procedure a const plan reaches. Reachability is a set, so
    /// plans are visited from a worklist in any order.
    fn markConstPlan(self: *Pass, root: LirProgram.ConstPlanId) Allocator.Error!void {
        try self.plan_stack.append(self.allocator, root);
        while (self.plan_stack.pop()) |plan_id| {
            const index = @backingInt(plan_id);
            if (index >= self.result.const_plans.items.len) reachableProcInvariant("const plan reference exceeds const_plans len");
            if (self.visited_plans[index]) continue;
            self.visited_plans[index] = true;

            switch (self.result.const_plans.items[index]) {
                .pending,
                .layout_only,
                .zst,
                .scalar,
                .str,
                .boxy_fn,
                => {},
                .list => |elem| try self.plan_stack.append(self.allocator, elem),
                .box => |boxed| try self.plan_stack.append(self.allocator, boxed),
                .tuple => |items| try self.plan_stack.appendSlice(self.allocator, items),
                .record => |fields| try self.plan_stack.appendSlice(self.allocator, fields),
                .tag_union => |variants| {
                    for (variants) |variant| try self.plan_stack.appendSlice(self.allocator, variant.payloads);
                },
                .named => |named| try self.plan_stack.append(self.allocator, named.backing),
                .fn_value => |set_id| {
                    const set = self.result.fn_sets.items[@backingInt(set_id)];
                    for (set.variants) |variant| {
                        for (variant.captures) |capture| try self.plan_stack.append(self.allocator, capture.plan);
                    }
                },
                .erased_fn => |set_id| {
                    const set = self.result.erased_fns.items[@backingInt(set_id)];
                    for (set.entries) |entry| {
                        try self.markProc(entry.entry);
                        for (entry.captures) |capture| try self.plan_stack.append(self.allocator, capture.plan);
                    }
                },
            }
        }
    }

    fn markStaticData(self: *Pass, id: LIR.StaticDataId) Allocator.Error!void {
        const index = @backingInt(id);
        if (index >= self.result.static_data_values.items.len) reachableProcInvariant("static data reference exceeds static_data_values len");
        if (self.reachable_static_data[index]) return;
        self.reachable_static_data[index] = true;
        try self.static_data_queue.append(self.allocator, id);
    }

    fn drainStaticDataQueue(self: *Pass) Allocator.Error!void {
        while (self.static_data_queue.pop()) |id| {
            const index = @backingInt(id);
            try self.markStaticDataOwner(index);
            const value = self.result.static_data_values.items[index];
            if (value.representation_of) |source| try self.markStaticData(source.slot);
            if (!self.static_data_exports.isPresent(index)) {
                if (value.parts) |parts| for (parts.children) |child| try self.markStaticData(child);
            }
            if (value.compile_time_root) |root| {
                if (root.role == .value) try self.markStaticData(root.role.value.failure_slot);
            }
        }
    }

    fn markStaticDataOwner(self: *Pass, index: usize) Allocator.Error!void {
        if (self.static_data_exports.get(index)) |export_id| {
            try self.markFrozenExport(export_id);
        } else if (self.result.static_data_values.items[index].initializer.get()) |initializer| {
            try self.markProc(initializer);
        } else if (self.result.static_data_values.items[index].parts) |parts| {
            if (parts.kind == .callable) try self.markProc(parts.kind.callable.proc);
        } else if (self.result.static_data_values.items[index].stored) |stored| {
            try self.markConstPlan(stored.plan);
        } else if (self.result.static_data_values.items[index].callable.get()) |procedure| {
            try self.markProc(procedure);
        } else if (self.frozen != null) {
            // A program lowered after some compile-time values completed
            // evaluates the rest itself.
            const root = self.result.static_data_values.items[index].compile_time_root orelse
                reachableProcInvariant("completed static data slot has no frozen export");
            if (!try self.evaluatesItself(root.module, root.root)) reachableProcInvariant("completed static data slot has no frozen export");
        } else if (self.result.static_data_values.items[index].compile_time_root == null) {
            reachableProcInvariant("static data slot has neither an initializer nor explicit compile-time ownership");
        }
    }

    fn markFrozenExport(self: *Pass, id: LirProgram.StaticDataSymbolId) Allocator.Error!void {
        const data = self.frozen.?;
        try self.export_queue.append(self.allocator, id);
        while (self.export_queue.pop()) |current| {
            const index = @backingInt(current);
            if (index >= data.exports.len) reachableProcInvariant("frozen relocation references an unknown data symbol");
            if (self.reachable_exports[index]) continue;
            self.reachable_exports[index] = true;
            const item = data.exports[index];
            if (item.value_id) |value_id| try self.markStaticData(value_id);
            for (item.relocations) |relocation| {
                if (relocation.procedure.get()) |procedure| try self.markProc(procedure);
                switch (relocation.target) {
                    .named => {},
                    .data_symbol => |target| try self.export_queue.append(self.allocator, target),
                }
            }
        }
    }

    fn assignCompactProcIds(self: *Pass) void {
        var next: u32 = 0;
        for (self.reachable, 0..) |is_reachable, old_index| {
            if (!is_reachable) continue;
            self.old_to_new.set(old_index, @fromBackingInt(@intCast(next)));
            next += 1;
        }
    }

    fn assignCompactStmtIds(self: *Pass) void {
        var next: u32 = 0;
        var reachable = self.reachable_stmts.iterator(.{});
        while (reachable.next()) |old_index| {
            self.old_stmt_to_new.set(old_index, @fromBackingInt(next));
            next += 1;
        }
    }

    fn assignCompactStaticDataIds(self: *Pass) void {
        var next: u32 = 0;
        for (self.reachable_static_data, 0..) |is_reachable, old_index| {
            if (!is_reachable) continue;
            self.old_static_data_to_new.set(old_index, @fromBackingInt(@intCast(next)));
            next += 1;
        }
    }

    fn remapReachableProcBodies(self: *Pass) Allocator.Error!void {
        self.visited_stmts.unsetAll();
        if (self.report_calls) try self.findCandidates();
        for (0..self.store.procSpecCount()) |index| {
            if (!self.reachable[index]) continue;
            const caller = self.old_to_new.get(index).?;
            const proc = self.store.getProcSpec(@fromBackingInt(@intCast(@as(u32, @intCast(index)))));
            if (proc.body.get()) |body| try self.remapStmtProcRefs(body, caller);
            const join_points = self.store.getJoinPointSpan(proc.join_points);
            for (0..join_points.len) |join_index| {
                const join_point = GuardedList.at(join_points, join_index);
                try self.remapStmtProcRefs(join_point.body, caller);
            }
        }
    }

    /// Mark the retained procedures only direct calls enter that are
    /// parameter-pruning candidates, by compact id.
    fn findCandidates(self: *Pass) Allocator.Error!void {
        var any = false;
        for (self.reachable, 0..) |is_reachable, index| {
            if (!is_reachable or self.entered[index]) continue;
            if (PruneProcParams.isCandidate(self.store.getProcSpecImmediate(@fromBackingInt(@intCast(index))))) any = true;
        }
        if (!any) return;
        var count: usize = 0;
        for (self.reachable) |is_reachable| count += @intFromBool(is_reachable);
        self.candidates = try self.allocator.alloc(bool, count);
        @memset(self.candidates, false);
        for (self.reachable, 0..) |is_reachable, index| {
            if (!is_reachable or self.entered[index]) continue;
            if (PruneProcParams.isCandidate(self.store.getProcSpecImmediate(@fromBackingInt(@intCast(index))))) {
                self.candidates[@backingInt(self.old_to_new.get(index).?)] = true;
            }
        }
    }

    fn remapStmtProcRefs(self: *Pass, body: LIR.CFStmtId, caller: LIR.LirProcSpecId) Allocator.Error!void {
        try self.stmt_stack.append(self.allocator, body);
        while (self.stmt_stack.pop()) |stmt_id| {
            const stmt_index = @backingInt(stmt_id);
            if (self.visited_stmts.isSet(stmt_index)) continue;
            self.visited_stmts.set(stmt_index);

            // The successors are pushed before the edges are remapped, so
            // the walk follows the old ids this table is indexed by.
            try BodyClone.appendSuccessors(self.store, &self.stmt_stack, stmt_id, self.allocator);
            try self.remapStmtRefs(stmt_id);
            BodyClone.redirectSuccessors(self.store, stmt_id, self, remapStmt);
            if (self.candidates.len != 0) {
                const stmt = self.store.getCFStmtImmediate(stmt_id);
                if (stmt.* == .assign_call and self.candidates[@backingInt(stmt.assign_call.proc)]) {
                    try self.call_sites.append(self.allocator, .{ .callee = stmt.assign_call.proc, .caller = caller, .stmt = self.remapStmt(stmt_id) });
                }
            }
        }
    }

    /// Rewrites the procedure and static-data references `stmt_id` carries
    /// (see `stmtRefs`) to the compact id space. A reference held in an
    /// out-of-line row is rewritten into a new row.
    fn remapStmtRefs(self: *Pass, stmt_id: LIR.CFStmtId) Allocator.Error!void {
        const stmt = self.store.getCFStmtPtr(stmt_id);
        switch (stmt.*) {
            .assign_call => |*call| call.proc = self.remapProc(call.proc),
            .assign_packed_erased_fn => |*packed_fn| {
                var data = self.store.stmtRow(packed_fn.data);
                data.proc = self.remapProc(data.proc);
                packed_fn.data = try self.store.addStmtRow(LIR.PackedErasedFnData, data);
            },
            .dyn => |*dyn| {
                var op = self.store.stmtRow(dyn.data);
                switch (op) {
                    .closure => |*closure| closure.proc = self.remapProc(closure.proc),
                    .frame_alloc, .erased_slot, .table_entry, .copy, .field_addr, .count_field, .list_item_addr, .box_payload_addr, .tag_discriminant, .tag_payload_addr, .record, .record_update, .tag, .list, .box, .eq, .hash, .inspect, .call_erased, .view, .adapt => {},
                }
                if (op == .closure) dyn.data = try self.store.addStmtRow(LIR.DynOp, op);
            },
            .assign_literal => |*literal| {
                switch (literal.value) {
                    .proc_ref => |*proc| proc.* = self.remapProc(proc.*),
                    .static_data => |*read| read.id = self.remapStaticData(read.id),
                    .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal => {},
                }
            },
            .init_uninitialized,
            .assign_ref,
            .assign_call_erased,
            .assign_low_level,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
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
            .ret,
            .crash,
            => {},
        }
    }

    fn remapReachableProcStmtRefs(self: *Pass) void {
        for (0..self.store.procSpecCount()) |index| {
            if (!self.reachable[index]) continue;
            const proc = self.store.getProcSpecPtr(@fromBackingInt(@intCast(@as(u32, @intCast(index)))));
            if (proc.body.get()) |body| proc.body = .some(self.remapStmt(body));
            const join_points = self.store.getJoinPointSpanMut(proc.join_points);
            for (0..join_points.len) |join_index| {
                const join_point = GuardedList.atPtr(join_points, join_index);
                join_point.body = self.remapStmt(join_point.body);
            }
        }
    }

    fn remapRootProcs(self: *Pass) void {
        for (self.result.root_procs.items) |*proc| {
            proc.* = self.remapProc(proc.*);
        }
        for (self.result.exported_procs.items) |*proc| {
            proc.* = self.remapProc(proc.*);
        }
    }

    fn remapConstRoots(self: *Pass) void {
        for (self.result.const_roots.items) |*root| {
            root.proc = self.remapProc(root.proc);
            if (root.value_slot) |slot| root.value_slot = self.remapStaticData(slot);
        }
        for (self.result.literal_roots.items) |*root| {
            root.proc = self.remapProc(root.proc);
            root.value_slot = self.remapStaticData(root.value_slot);
        }
    }

    fn remapStaticDataInitializers(self: *Pass) void {
        for (self.result.requested_layouts.items) |*request| {
            if (request.initializer.get()) |initializer| request.initializer = .some(self.remapProc(initializer));
        }
        for (self.result.static_data_values.items, 0..) |*value, index| {
            if (!self.reachable_static_data[index]) continue;
            if (value.initializer.get()) |initializer| value.initializer = .some(self.remapProc(initializer));
            if (value.callable.get()) |procedure| value.callable = .some(self.remapProc(procedure));
            if (value.representation_of) |*source| source.slot = self.remapStaticData(source.slot);
            if (value.parts) |*parts| {
                if (self.static_data_exports.isPresent(index)) {
                    // Frozen bytes and relocations replace these edges.
                    // Discard them only during actual compaction, never
                    // during read-only code-demand collection.
                    self.allocator.free(parts.children);
                    value.parts = null;
                } else {
                    for (parts.children) |*child| child.* = self.remapStaticData(child.*);
                    if (parts.kind == .callable) parts.kind.callable.proc = self.remapProc(parts.kind.callable.proc);
                }
            }
            if (value.compile_time_root) |*root| {
                if (root.role == .value) {
                    root.role.value.failure_slot = self.remapStaticData(root.role.value.failure_slot);
                }
            }
        }
    }

    /// Compaction renumbers slots, and a kept node's old owner may be gone
    /// while a kept value still points into its data, so every kept node is
    /// renamed after the first kept value that reaches it: `roc__d{slot}_{k}`
    /// in the order a walk from each value in export order finds them.
    fn renameFrozenNodes(allocator: Allocator, compact: []LirProgram.StaticDataExport) Allocator.Error!void {
        const named = try allocator.alloc(bool, compact.len);
        defer allocator.free(named);
        for (compact, named) |item, *is_named| is_named.* = item.value_id != null;
        var pending = std.ArrayList(usize).empty;
        defer pending.deinit(allocator);
        for (compact, 0..) |root, root_index| {
            const slot = root.value_id orelse continue;
            var next: u32 = 1;
            pending.clearRetainingCapacity();
            try pending.append(allocator, root_index);
            var cursor: usize = 0;
            while (cursor < pending.items.len) : (cursor += 1) {
                for (compact[pending.items[cursor]].relocations) |relocation| {
                    const target: usize = switch (relocation.target) {
                        .data_symbol => |id| @backingInt(id),
                        .named => continue,
                    };
                    if (named[target]) continue;
                    named[target] = true;
                    const name = try LirProgram.staticDataNodeSymbolName(allocator, @backingInt(slot), next);
                    next += 1;
                    allocator.free(compact[target].symbol_name);
                    compact[target].symbol_name = name;
                    try pending.append(allocator, target);
                }
            }
        }
        for (named) |is_named| {
            if (!is_named) reachableProcInvariant("retained frozen data is reachable from no retained value");
        }
    }

    fn remapFrozenExports(self: *Pass) Allocator.Error!void {
        const data = self.frozen orelse return;
        var count: usize = 0;
        for (self.reachable_exports, 0..) |keep, index| {
            if (!keep) continue;
            self.old_export_to_new.set(index, @fromBackingInt(@intCast(count)));
            count += 1;
        }
        const compact = try data.allocator.alloc(LirProgram.StaticDataExport, count);
        errdefer data.allocator.free(compact);
        var named_targets = std.StringHashMap([]const u8).init(data.allocator);
        defer named_targets.deinit();
        var initialized: usize = 0;
        errdefer for (compact[0..initialized]) |item| {
            data.allocator.free(item.symbol_name);
            for (item.relocations) |relocation| {
                if (relocation.owns_target_symbol_name) data.allocator.free(relocation.target_symbol_name);
            }
            data.allocator.free(item.relocations);
        };
        // Copy the exact retained symbol-name allocations before pruning exports:
        // a retained relocation may borrow its name from a discarded row. Value
        // bytes stay in place and transfer only when the entire plan succeeds.
        for (data.exports, 0..) |item, index| {
            if (!self.reachable_exports[index]) continue;
            const value_id = if (item.value_id) |id| self.remapStaticData(id) else null;
            const name = if (value_id) |id|
                try LirProgram.staticDataSymbolName(data.allocator, id)
            else
                try data.allocator.dupe(u8, item.symbol_name);
            errdefer data.allocator.free(name);
            const relocations = try data.allocator.alloc(LirProgram.StaticDataRelocation, item.relocations.len);
            errdefer data.allocator.free(relocations);
            var written: usize = 0;
            errdefer for (relocations[0..written]) |relocation| {
                if (relocation.owns_target_symbol_name) data.allocator.free(relocation.target_symbol_name);
            };
            for (item.relocations, relocations) |source, *dest| {
                dest.* = source;
                dest.owns_target_symbol_name = false;
                if (source.procedure.get()) |proc| dest.procedure = .some(self.remapProc(proc));
                switch (source.target) {
                    .named => {
                        if (named_targets.get(source.target_symbol_name)) |existing| {
                            dest.target_symbol_name = existing;
                        } else {
                            const owned = try data.allocator.dupe(u8, source.target_symbol_name);
                            errdefer data.allocator.free(owned);
                            try named_targets.put(source.target_symbol_name, owned);
                            dest.target_symbol_name = owned;
                            dest.owns_target_symbol_name = true;
                        }
                    },
                    .data_symbol => |old_target| {
                        dest.target = .{ .data_symbol = self.old_export_to_new.get(@backingInt(old_target)) orelse
                            reachableProcInvariant("retained frozen relocation targets pruned data") };
                    },
                }
                written += 1;
            }
            compact[initialized] = item;
            compact[initialized].symbol_name = name;
            compact[initialized].value_id = value_id;
            compact[initialized].relocations = relocations;
            initialized += 1;
        }
        try renameFrozenNodes(data.allocator, compact);
        for (compact) |item| {
            for (@constCast(item.relocations)) |*relocation| {
                if (relocation.target == .data_symbol)
                    relocation.target_symbol_name = compact[@backingInt(relocation.target.data_symbol)].symbol_name;
            }
        }
        for (data.exports, 0..) |item, index| {
            data.allocator.free(item.symbol_name);
            if (!self.reachable_exports[index]) {
                data.allocator.free(item.bytes);
            }
            for (item.relocations) |relocation| {
                if (relocation.owns_target_symbol_name) data.allocator.free(relocation.target_symbol_name);
            }
            data.allocator.free(item.relocations);
        }
        data.allocator.free(data.exports);
        data.exports = compact;
    }

    fn remapErasedFns(self: *Pass) Allocator.Error!void {
        for (self.result.erased_fns.items) |*set| {
            var kept_count: usize = 0;
            for (set.entries) |entry| {
                if (self.maybeRemapProc(entry.entry) != null) kept_count += 1;
            }

            const old_entries = set.entries;
            if (kept_count == 0) {
                for (old_entries) |entry| {
                    if (entry.captures.len > 0) self.allocator.free(entry.captures);
                    if (entry.template) |template| {
                        @import("check").ConstStore.freeVector(self.allocator, template.evidence);
                        if (template.evidence_frames.len > 0) self.allocator.free(template.evidence_frames);
                    }
                }
                if (old_entries.len > 0) self.allocator.free(old_entries);
                set.entries = &.{};
                continue;
            }

            const new_entries = try self.allocator.alloc(LirProgram.ErasedFn, kept_count);
            var write: usize = 0;
            for (old_entries) |entry| {
                if (self.maybeRemapProc(entry.entry)) |new_proc| {
                    new_entries[write] = entry;
                    new_entries[write].entry = new_proc;
                    write += 1;
                } else {
                    if (entry.captures.len > 0) self.allocator.free(entry.captures);
                    if (entry.template) |template| {
                        @import("check").ConstStore.freeVector(self.allocator, template.evidence);
                        if (template.evidence_frames.len > 0) self.allocator.free(template.evidence_frames);
                    }
                }
            }
            if (old_entries.len > 0) self.allocator.free(old_entries);
            set.entries = new_entries;
        }
    }

    fn remapComptimeSites(self: *Pass) void {
        for (self.result.comptime_sites.items) |*site| {
            if (self.maybeRemapProc(site.proc)) |proc| {
                site.proc = proc;
            }
        }
    }

    fn compactProcSpecs(self: *Pass) void {
        self.store.compactProcSpecs(self.reachable);
    }

    fn compactCFStmts(self: *Pass) Allocator.Error!void {
        try self.store.compactCFStmts(&self.reachable_stmts);
    }

    fn compactStaticDataValues(self: *Pass) void {
        var write: usize = 0;
        for (self.result.static_data_values.items, 0..) |value, old_index| {
            if (!self.reachable_static_data[old_index]) {
                if (value.parts) |parts| self.allocator.free(parts.children);
                continue;
            }
            self.result.static_data_values.items[write] = value;
            write += 1;
        }
        self.result.static_data_values.shrinkRetainingCapacity(write);
    }

    /// Checks compiler invariants only, so release builds skip the scan.
    fn verifyReachableProcRefs(self: *Pass) Allocator.Error!void {
        if (builtin.mode != .debug) return;
        const proc_count = self.store.procSpecCount();
        const stmt_count = self.store.cfStmtCount();
        for (self.result.root_procs.items) |proc| {
            if (@backingInt(proc) >= proc_count) reachableProcInvariant("root proc exceeds compact proc_specs len");
        }
        for (self.result.exported_procs.items) |proc| {
            if (@backingInt(proc) >= proc_count) reachableProcInvariant("exported proc exceeds compact proc_specs len");
        }
        for (self.result.const_roots.items) |root| {
            if (@backingInt(root.proc) >= proc_count) reachableProcInvariant("const root proc exceeds compact proc_specs len");
        }
        for (self.result.literal_roots.items) |root| {
            if (@backingInt(root.proc) >= proc_count) reachableProcInvariant("literal root proc exceeds compact proc_specs len");
        }
        for (self.result.requested_layouts.items) |request| {
            if (request.initializer.get()) |initializer| {
                self.verifyProcRef(initializer, proc_count);
                if (!self.store.getProcSpecImmediate(initializer).is_static_initializer) {
                    reachableProcInvariant("requested static initializer was marked as a runtime proc");
                }
                if (self.result.const_plans.items[@backingInt(request.plan)] != .layout_only) {
                    reachableProcInvariant("requested static initializer retained a ConstStore storage plan");
                }
            }
        }
        for (self.result.static_data_values.items) |value| {
            if (value.initializer.get()) |initializer| {
                self.verifyProcRef(initializer, proc_count);
                if (!self.store.getProcSpecImmediate(initializer).is_static_initializer) {
                    reachableProcInvariant("internal static initializer was marked as a runtime proc");
                }
            }
            if (value.callable.get()) |procedure| {
                self.verifyProcRef(procedure, proc_count);
                if (self.store.getProcSpecImmediate(procedure).is_static_initializer) {
                    reachableProcInvariant("a static callable named a static initializer");
                }
            }
        }
        if (self.store.procDebugNameCount() != proc_count) reachableProcInvariant("proc debug names are not parallel to compact proc_specs");
        for (0..self.store.procSpecCount()) |proc_index| {
            const proc = self.store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
            if (proc.body.get()) |body| self.verifyStmtRef(body, stmt_count) else if (proc.hosted.get() == null and !proc.external) {
                reachableProcInvariant("retained Roc proc has no body");
            }
            const join_points = self.store.getJoinPointSpan(proc.join_points);
            for (0..join_points.len) |index| {
                const join_point = GuardedList.at(join_points, index);
                self.verifyStmtRef(join_point.body, stmt_count);
            }
        }
        for (0..self.store.cfStmtCount()) |stmt_index| {
            try self.verifyStmtRefs(@fromBackingInt(@intCast(@as(u32, @intCast(stmt_index)))), proc_count, stmt_count);
        }
    }

    fn remapProc(self: *Pass, old: LIR.LirProcSpecId) LIR.LirProcSpecId {
        return self.maybeRemapProc(old) orelse reachableProcInvariant("reachable proc edge pointed at pruned proc");
    }

    fn maybeRemapProc(self: *Pass, old: LIR.LirProcSpecId) ?LIR.LirProcSpecId {
        const index = @backingInt(old);
        if (index >= self.old_to_new.len()) reachableProcInvariant("proc reference exceeds old proc_specs len");
        return self.old_to_new.get(index);
    }

    fn remapStaticData(self: *Pass, old: LIR.StaticDataId) LIR.StaticDataId {
        const index = @backingInt(old);
        if (index >= self.old_static_data_to_new.len()) reachableProcInvariant("static data reference exceeds old static_data_values len");
        return self.old_static_data_to_new.get(index) orelse reachableProcInvariant("reachable static data edge pointed at pruned static data");
    }

    fn remapStmt(self: *Pass, old: LIR.CFStmtId) LIR.CFStmtId {
        const index = @backingInt(old);
        if (index >= self.old_stmt_to_new.len()) reachableProcInvariant("stmt reference exceeds old cf_stmts len");
        return self.old_stmt_to_new.get(index) orelse reachableProcInvariant("reachable stmt edge pointed at pruned stmt");
    }

    fn verifyProcRef(_: *Pass, proc: LIR.LirProcSpecId, proc_count: usize) void {
        if (@backingInt(proc) >= proc_count) reachableProcInvariant("stmt proc reference exceeds compact proc_specs len");
    }

    fn verifyStaticDataRef(self: *Pass, id: LIR.StaticDataId) void {
        if (@backingInt(id) >= self.result.static_data_values.items.len) {
            reachableProcInvariant("stmt static data reference exceeds compact static_data_values len");
        }
    }

    fn verifyStmtRef(_: *Pass, stmt: LIR.CFStmtId, stmt_count: usize) void {
        if (@backingInt(stmt) >= stmt_count) reachableProcInvariant("stmt edge exceeds compact cf_stmts len");
    }

    fn verifyStmtRefs(self: *Pass, stmt_id: LIR.CFStmtId, proc_count: usize, stmt_count: usize) Allocator.Error!void {
        const refs = stmtRefs(self.store, self.store.getCFStmt(stmt_id));
        for (refs.procs) |callee| if (callee) |id| self.verifyProcRef(id, proc_count);
        if (refs.static_data) |id| self.verifyStaticDataRef(id);
        self.stmt_stack.clearRetainingCapacity();
        try BodyClone.appendSuccessors(self.store, &self.stmt_stack, stmt_id, self.allocator);
        for (self.stmt_stack.items) |successor| self.verifyStmtRef(successor, stmt_count);
    }
};

/// The procedure and static-data references one statement carries: a call's
/// callee, a packed erased function's entry, and a literal's procedure,
/// or static data slot.
const StmtRefs = struct {
    procs: [2]?LIR.LirProcSpecId = .{ null, null },
    static_data: ?LIR.StaticDataId = null,
};

fn stmtRefs(store: *const LirStore, stmt: LIR.CFStmt) StmtRefs {
    switch (stmt) {
        .assign_call => |call| return .{ .procs = .{ call.proc, null } },
        .assign_packed_erased_fn => |packed_fn| return .{ .procs = .{ store.stmtRow(packed_fn.data).proc, null } },
        .dyn => |dyn| return switch (store.stmtRow(dyn.data)) {
            .closure => |closure| .{ .procs = .{ closure.proc, null } },
            .frame_alloc, .erased_slot, .table_entry, .copy, .field_addr, .count_field, .list_item_addr, .box_payload_addr, .tag_discriminant, .tag_payload_addr, .record, .record_update, .tag, .list, .box, .eq, .hash, .inspect, .call_erased, .view, .adapt => .{},
        },
        .assign_literal => |literal| {
            var refs: StmtRefs = .{};
            switch (literal.value) {
                .proc_ref => |proc| refs.procs[0] = proc,
                .static_data => |read| refs.static_data = read.id,
                .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal => {},
            }
            return refs;
        },
        .init_uninitialized,
        .assign_ref,
        .assign_call_erased,
        .assign_low_level,
        .assign_list,
        .assign_struct,
        .assign_tag,
        .store_struct,
        .store_tag,
        .set_local,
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
        .ret,
        .crash,
        => return .{},
    }
}

fn reachableProcInvariant(msg: []const u8) noreturn {
    base.invariant("reachable procs invariant violated: {s}", .{msg});
}

test "reachable proc pass compacts proc specs and remaps root ids" {
    var result = try LirProgram.Result.init(std.testing.allocator, base.target.TargetUsize.native);
    defer result.deinit();

    const value = try result.store.addLocal(.{ .layout_idx = .zst });
    const live_body = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const live_proc = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(7),
        .args = LIR.LocalSpan.empty(),
        .body = .some(live_body),
        .ret_layout = .zst,
    }, .none);

    const dead_callee_body = try result.store.addCFStmt(.runtime_error, .test_fixture);
    const dead_callee = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(6),
        .args = LIR.LocalSpan.empty(),
        .body = .some(dead_callee_body),
        .ret_layout = .zst,
    }, .none);
    const dead_caller_ret = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const dead_caller_body = try result.store.addCFStmt(.{ .assign_call = .{
        .target = value,
        .proc = dead_callee,
        .args = LIR.LocalSpan.empty(),
        .next = dead_caller_ret,
    } }, .test_fixture);
    _ = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = LIR.LocalSpan.empty(),
        .body = .some(dead_caller_body),
        .ret_layout = .zst,
    }, .none);

    const root_ret = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const root_body = try result.store.addCFStmt(.{ .assign_call = .{
        .target = value,
        .proc = live_proc,
        .args = LIR.LocalSpan.empty(),
        .next = root_ret,
    } }, .test_fixture);
    const root_proc = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = LIR.LocalSpan.empty(),
        .body = .some(root_body),
        .ret_layout = .zst,
    }, .none);
    try result.root_procs.append(std.testing.allocator, root_proc);

    try run(&result);

    try std.testing.expectEqual(@as(usize, 2), result.store.procSpecCount());
    try std.testing.expectEqual(@as(usize, 3), result.store.cfStmtCount());
    try std.testing.expectEqual(@as(u32, 1), @backingInt(result.root_procs.items[0]));
    const compact_root = result.store.getProcSpec(result.root_procs.items[0]);
    const call = result.store.getCFStmtImmediate(compact_root.body.get().?).assign_call;
    try std.testing.expectEqual(@as(u32, 0), @backingInt(call.proc));
}

test "reachable proc pass follows static initializer proc refs" {
    var result = try LirProgram.Result.init(std.testing.allocator, base.target.TargetUsize.native);
    defer result.deinit();

    const value = try result.store.addLocal(.{ .layout_idx = .zst });
    const callable_body = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const callable_proc = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(6),
        .args = LIR.LocalSpan.empty(),
        .body = .some(callable_body),
        .ret_layout = .zst,
    }, .none);

    const initializer_ret = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const initializer_body = try result.store.addCFStmt(.{ .assign_literal = .{
        .target = value,
        .value = .{ .proc_ref = callable_proc },
        .next = initializer_ret,
    } }, .test_fixture);
    const initializer = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = LIR.LocalSpan.empty(),
        .body = .some(initializer_body),
        .ret_layout = .zst,
        .is_static_initializer = true,
    }, .none);

    const static_data: LIR.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(result.static_data_values.items.len))));
    try result.static_data_values.append(std.testing.allocator, .{
        .initializer = .some(initializer),
        .layout_idx = .zst,
    });

    const root_ret = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const root_body = try result.store.addCFStmt(.{ .assign_literal = .{
        .target = value,
        .value = .{ .static_data = .{ .id = static_data } },
        .next = root_ret,
    } }, .test_fixture);
    const root_proc = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = LIR.LocalSpan.empty(),
        .body = .some(root_body),
        .ret_layout = .zst,
    }, .none);
    try result.root_procs.append(std.testing.allocator, root_proc);

    try run(&result);

    try std.testing.expectEqual(@as(usize, 3), result.store.procSpecCount());
    try std.testing.expectEqual(@as(usize, 1), result.static_data_values.items.len);
    try std.testing.expectEqual(@as(u32, 1), @backingInt(result.static_data_values.items[0].initializer.get().?));
    try std.testing.expectEqual(@as(u32, 2), @backingInt(result.root_procs.items[0]));
    const compact_initializer = result.store.getProcSpec(result.static_data_values.items[0].initializer.get().?);
    try std.testing.expect(compact_initializer.is_static_initializer);
    const initializer_proc_ref = result.store.getCFStmtImmediate(compact_initializer.body.get().?).assign_literal.value.proc_ref;
    try std.testing.expectEqual(@as(u32, 0), @backingInt(initializer_proc_ref));
}

test "reachable proc pass follows packed erased callable refs in static initializers" {
    var result = try LirProgram.Result.init(std.testing.allocator, base.target.TargetUsize.native);
    defer result.deinit();

    const value = try result.store.addLocal(.{ .layout_idx = .zst });
    const callable_body = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const callable_proc = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = LIR.LocalSpan.empty(),
        .body = .some(callable_body),
        .ret_layout = .zst,
    }, .none);

    const initializer_ret = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const initializer_body = try result.store.addCFStmt(.{ .assign_packed_erased_fn = .{
        .target = value,
        .data = try result.store.addStmtRow(LIR.PackedErasedFnData, .{
            .proc = callable_proc,
            .capture = .none,
            .capture_layout = .none,
            .on_drop = .none,
        }),
        .next = initializer_ret,
    } }, .test_fixture);
    const initializer = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = LIR.LocalSpan.empty(),
        .body = .some(initializer_body),
        .ret_layout = .zst,
        .is_static_initializer = true,
    }, .none);

    const static_data: LIR.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(result.static_data_values.items.len))));
    try result.static_data_values.append(std.testing.allocator, .{
        .initializer = .some(initializer),
        .layout_idx = .zst,
    });

    const root_ret = try result.store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const root_body = try result.store.addCFStmt(.{ .assign_literal = .{
        .target = value,
        .value = .{ .static_data = .{ .id = static_data } },
        .next = root_ret,
    } }, .test_fixture);
    const root_proc = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = LIR.LocalSpan.empty(),
        .body = .some(root_body),
        .ret_layout = .zst,
    }, .none);
    try result.root_procs.append(std.testing.allocator, root_proc);

    try run(&result);

    try std.testing.expectEqual(@as(usize, 3), result.store.procSpecCount());
    try std.testing.expectEqual(@as(usize, 1), result.static_data_values.items.len);
    try std.testing.expectEqual(@as(u32, 1), @backingInt(result.static_data_values.items[0].initializer.get().?));
    try std.testing.expectEqual(@as(u32, 2), @backingInt(result.root_procs.items[0]));
    const compact_initializer = result.store.getProcSpec(result.static_data_values.items[0].initializer.get().?);
    try std.testing.expect(compact_initializer.is_static_initializer);
    const packed_erased_proc = result.store.stmtRow(result.store.getCFStmtImmediate(compact_initializer.body.get().?).assign_packed_erased_fn.data).proc;
    try std.testing.expectEqual(@as(u32, 0), @backingInt(packed_erased_proc));
}

test "frozen runtime data prunes witnesses and remaps callable and data identities" {
    const allocator = std.testing.allocator;
    var result = try LirProgram.Result.init(allocator, base.target.TargetUsize.native);
    defer result.deinit();
    const local = try result.store.addLocal(.{ .layout_idx = .zst });
    const ret = try result.store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    _ = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = .empty(),
        .body = .some(ret),
        .ret_layout = .zst,
        .is_static_initializer = true,
    }, .none);
    const callable = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .native_code_revision = 7,
        .args = .empty(),
        .body = .some(ret),
        .ret_layout = .zst,
    }, .none);
    const discarded_slot: LIR.StaticDataId = @fromBackingInt(@intCast(result.static_data_values.items.len));
    try result.static_data_values.append(allocator, .{ .initializer = .none, .layout_idx = .zst });
    const retained_slot: LIR.StaticDataId = @fromBackingInt(@intCast(result.static_data_values.items.len));
    try result.static_data_values.append(allocator, .{ .initializer = .none, .layout_idx = .zst });
    const body = try result.store.addCFStmt(.{ .assign_literal = .{
        .target = local,
        .value = .{ .static_data = .{ .id = retained_slot } },
        .next = ret,
    } }, .test_fixture);
    const runtime = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .native_code_revision = 11,
        .args = .empty(),
        .body = .some(body),
        .ret_layout = .zst,
    }, .none);
    try result.root_procs.append(allocator, runtime);
    const exports = try allocator.alloc(LirProgram.StaticDataExport, 3);
    for (exports, 0..) |*item, index| {
        item.* = .{
            .symbol_name = try std.fmt.allocPrint(allocator, "frozen_{d}", .{index}),
            .bytes = try allocator.alloc(u8, 0),
            .alignment = 1,
            .is_exported = false,
        };
    }
    var frozen = LirProgram.FrozenStaticData{ .allocator = allocator, .exports = exports };
    defer frozen.deinit();
    exports[0].value_id = discarded_slot;
    exports[1].value_id = retained_slot;
    exports[2].distinct = @fromBackingInt(41);
    const root_relocations = try allocator.alloc(LirProgram.StaticDataRelocation, 1);
    root_relocations[0] = .{
        .offset = 0,
        .target_symbol_name = exports[2].symbol_name,
        .target = .{ .data_symbol = @fromBackingInt(@intCast(2)) },
    };
    exports[1].relocations = root_relocations;
    const shared_name = try allocator.dupe(u8, "callable");
    const discarded_relocations = try allocator.alloc(LirProgram.StaticDataRelocation, 1);
    discarded_relocations[0] = .{
        .offset = 0,
        .target_symbol_name = shared_name,
        .owns_target_symbol_name = true,
        .kind = .function_pointer,
        .procedure = .some(callable),
    };
    exports[0].relocations = discarded_relocations;
    const callable_relocations = try allocator.alloc(LirProgram.StaticDataRelocation, 1);
    callable_relocations[0] = .{
        .offset = 0,
        .target_symbol_name = shared_name,
        .kind = .function_pointer,
        .procedure = .some(callable),
    };
    exports[2].relocations = callable_relocations;

    try runWithFrozen(&result, &frozen);
    try std.testing.expectEqual(@as(usize, 2), result.store.procSpecCount());
    try std.testing.expectEqual(@as(usize, 1), result.static_data_values.items.len);
    try std.testing.expectEqual(@as(u32, 1), @backingInt(result.root_procs.items[0]));
    try std.testing.expectEqual(@as(usize, 2), frozen.exports.len);
    try std.testing.expectEqual(@as(u32, 0), @backingInt(frozen.exports[0].value_id.?));
    try std.testing.expectEqualStrings("roc__d0", frozen.exports[0].symbol_name);
    // The retained value's node is renamed after its new slot.
    try std.testing.expectEqualStrings("roc__d0_1", frozen.exports[1].symbol_name);
    // Its identity is not its name, and stays.
    try std.testing.expectEqual(@as(u32, 41), @backingInt(frozen.exports[1].distinct.?));
    try std.testing.expectEqual(@as(u32, 1), @backingInt(frozen.exports[0].relocations[0].target.data_symbol));
    try std.testing.expectEqualStrings(frozen.exports[1].symbol_name, frozen.exports[0].relocations[0].target_symbol_name);
    try std.testing.expectEqual(@as(u32, 0), @backingInt(frozen.exports[1].relocations[0].procedure.get().?));
    try std.testing.expectEqualStrings("callable", frozen.exports[1].relocations[0].target_symbol_name);
    try std.testing.expect(frozen.exports[1].relocations[0].owns_target_symbol_name);
    try std.testing.expectEqual(@as(u64, 7), result.store.getProcSpecImmediate(frozen.exports[1].relocations[0].procedure.get().?).native_code_revision);
    try std.testing.expectEqual(@as(u64, 11), result.store.getProcSpecImmediate(result.root_procs.items[0]).native_code_revision);
}

test "CTFE code demand retains union identities and omits runtime-only procedure" {
    const allocator = std.testing.allocator;
    var result = try LirProgram.Result.init(allocator, base.target.TargetUsize.native);
    defer result.deinit();
    const local = try result.store.addLocal(.{ .layout_idx = .zst });
    const ret = try result.store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    var procs: [3]LIR.LirProcSpecId = undefined;
    for (&procs) |*proc| proc.* = try result.store.addProcSpec(.{
        .name = result.store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = .empty(),
        .body = .some(ret),
        .ret_layout = .zst,
    }, .none);
    try result.root_procs.appendSlice(allocator, &.{ procs[0], procs[1] });
    const callable_slot: LIR.StaticDataId = @fromBackingInt(@intCast(result.static_data_values.items.len));
    try result.static_data_values.append(allocator, .{
        .initializer = .none,
        .layout_idx = .opaque_ptr,
        .parts = .{ .kind = .{ .callable = .{ .proc = procs[2] } }, .children = try allocator.alloc(LIR.StaticDataId, 0) },
    });
    var exports = [_]LirProgram.StaticDataExport{.{
        .value_id = callable_slot,
        .symbol_name = "callable",
        .bytes = &.{},
        .alignment = 1,
        .is_exported = false,
        .relocations = &.{.{
            .offset = 0,
            .target_symbol_name = "callable_proc",
            .procedure = .some(procs[2]),
            .kind = .function_pointer,
        }},
    }};
    const demand = try collectProcDemand(allocator, &result, &.{procs[0]}, &exports);
    defer allocator.free(demand);
    try std.testing.expectEqualSlices(LIR.LirProcSpecId, &.{ procs[0], procs[2] }, demand);
    try std.testing.expectEqual(@as(usize, 3), result.store.procSpecCount());
    try std.testing.expectEqualSlices(LIR.LirProcSpecId, &.{ procs[0], procs[1] }, result.root_procs.items);
    for (result.store.getProcSpecs()) |proc| try std.testing.expectEqual(ret, proc.body.get().?);
    try std.testing.expectEqual(@as(u32, 2), @backingInt(exports[0].relocations[0].procedure.get().?));
    try std.testing.expectEqual(procs[2], result.static_data_values.items[0].parts.?.kind.callable.proc);
}

test "erased callable pruning frees evidence for fully and partly discarded sets" {
    const allocator = std.testing.allocator;
    var result = try LirProgram.Result.init(allocator, base.target.TargetUsize.native);
    defer result.deinit();
    const local = try result.store.addLocal(.{ .layout_idx = .zst });
    const body = try result.store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const live = try result.store.addProcSpec(.{ .name = result.store.freshSyntheticSymbol(), .identity = LIR.ProcIdentity.forTest(1), .args = .empty(), .body = .some(body), .ret_layout = .zst }, .none);
    const dead = try result.store.addProcSpec(.{ .name = result.store.freshSyntheticSymbol(), .identity = LIR.ProcIdentity.forTest(1), .args = .empty(), .body = .some(body), .ret_layout = .zst }, .none);
    try result.root_procs.append(allocator, live);
    const callable_layout = try result.layouts.insertErasedCallable();
    for ([_][]const LIR.LirProcSpecId{ &.{dead}, &.{ live, dead } }) |procs| {
        const entries = try allocator.alloc(LirProgram.ErasedFn, procs.len);
        for (entries, procs) |*entry, proc| {
            entry.* = .{
                .entry = proc,
                // Reachability consumes the procedure ID, while evidence
                // and frames remain independently owned template storage.
                .template = .{
                    .fn_def = undefined,
                    .source_fn_ty = undefined,
                    .source_fn_key = undefined,
                    .evidence = .{ .nodes = try allocator.dupe(@import("check").ConstStore.ConstFnEvidence, &.{.checked_error}) },
                    .evidence_frames = try allocator.dupe(@import("check").ConstStore.ConstFnEvidenceFrame, &.{.{ .scope_id = .root, .parent = .none, .roots_start = 0, .roots_len = 1 }}),
                },
            };
        }
        try result.erased_fns.append(allocator, .{ .layout = callable_layout, .entries = entries });
    }
    try run(&result);
    try std.testing.expectEqual(@as(usize, 0), result.erased_fns.items[0].entries.len);
    try std.testing.expectEqual(@as(usize, 1), result.erased_fns.items[1].entries.len);
    try std.testing.expectEqual(@as(usize, 1), result.erased_fns.items[1].entries[0].template.?.evidence.nodes.len);
    try std.testing.expectEqual(@as(usize, 1), result.erased_fns.items[1].entries[0].template.?.evidence_frames.len);
}

test "a join that an earlier rewrite left behind keeps no procedure" {
    var result = try LirProgram.Result.init(std.testing.allocator, base.target.TargetUsize.native);
    defer result.deinit();
    const store = &result.store;
    const value = try store.addLocal(.{ .layout_idx = .zst });
    const only_dead_calls = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = LIR.LocalSpan.empty(),
        .body = .some(try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture)),
        .ret_layout = .zst,
    }, .none);
    const dead: LIR.JoinPoint = .{
        .id = @fromBackingInt(1),
        .params = .empty(),
        .body = try store.addCFStmt(.{ .assign_call = .{
            .target = value,
            .proc = only_dead_calls,
            .args = LIR.LocalSpan.empty(),
            .next = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture),
        } }, .test_fixture),
    };
    const live: LIR.JoinPoint = .{
        .id = @fromBackingInt(2),
        .params = .empty(),
        .body = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture),
    };
    const root = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = LIR.LocalSpan.empty(),
        .body = .some(try store.addCFStmt(.{ .join = .{
            .id = live.id,
            .params = live.params,
            .body = live.body,
            .remainder = try store.addCFStmt(.{ .jump = .{ .target = live.id } }, .test_fixture),
        } }, .test_fixture)),
        .ret_layout = .zst,
    }, .none);
    const inventory = try store.addJoinPointSpan(&.{ dead, live });
    store.getProcSpecPtr(root).join_points = inventory;
    try result.root_procs.append(std.testing.allocator, root);

    try run(&result);

    try std.testing.expectEqual(@as(usize, 1), result.store.procSpecCount());
    const joins = result.store.getJoinPointSpan(result.store.getProcSpecImmediate(result.root_procs.items[0]).join_points);
    try std.testing.expectEqual(1, joins.len);
    try std.testing.expectEqual(live.id, GuardedList.at(joins, 0).id);
}
