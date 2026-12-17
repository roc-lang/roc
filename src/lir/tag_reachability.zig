//! Removes LIR switch edges whose discriminants cannot be produced.
//!
//! The pass is intentionally layout-neutral: it tracks values that LIR
//! statements construct or return, but it never changes tag-union layouts,
//! variant slots, or discriminants. It runs before ARC so deleted branches do
//! not need ownership repair.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const BodyClone = @import("body_clone.zig");

const LIR = core.LIR;
const LirProgram = core.Program;
const LirStore = core.LirStore;
const GuardedList = collections.GuardedList;
const Allocator = std.mem.Allocator;

// Deterministic work accounting for tests; compiled out of production.
threadlocal var analyzed_statements: usize = 0;

/// Analyze possible tag values and bypass switches that cannot take some of
/// their outgoing edges.
pub fn run(result: *LirProgram.Result) Allocator.Error!void {
    var pass = try Pass.init(result);
    defer pass.deinit();
    try pass.run();
}

const PayloadSlot = struct {
    variant: u32,
    /// The payload field read; absent for a read of the whole payload struct.
    payload: collections.OptionalU32,
};

/// Known discriminants of a tag value. Discriminants below 64 are bits of
/// `low`; the rare larger ones are listed in `high`, which is sized exactly.
const TagSet = struct {
    all: bool = false,
    low: u64 = 0,
    high: []u32 = &.{},

    fn deinit(self: *TagSet, allocator: Allocator) void {
        allocator.free(self.high);
    }

    fn markAll(self: *TagSet, allocator: Allocator) bool {
        if (self.all) return false;
        allocator.free(self.high);
        self.high = &.{};
        self.low = 0;
        self.all = true;
        return true;
    }

    fn add(self: *TagSet, allocator: Allocator, value: u32) Allocator.Error!bool {
        if (self.all) return false;
        if (value < 64) {
            const bit = @as(u64, 1) << @intCast(value);
            if (self.low & bit != 0) return false;
            self.low |= bit;
            return true;
        }
        if (std.mem.findScalar(u32, self.high, value) != null) return false;
        const grown = try allocator.alloc(u32, self.high.len + 1);
        @memcpy(grown[0..self.high.len], self.high);
        grown[self.high.len] = value;
        allocator.free(self.high);
        self.high = grown;
        return true;
    }

    fn mergeFrom(self: *TagSet, allocator: Allocator, other: *const TagSet) Allocator.Error!bool {
        if (self.all) return false;
        if (other.all) return self.markAll(allocator);
        var changed = other.low & ~self.low != 0;
        self.low |= other.low;
        for (other.high) |value| {
            if (try self.add(allocator, value)) changed = true;
        }
        return changed;
    }

    fn contains(self: *const TagSet, value: u32) bool {
        if (self.all) return true;
        if (value < 64) return self.low & (@as(u64, 1) << @intCast(value)) != 0;
        return std.mem.findScalar(u32, self.high, value) != null;
    }

    fn count(self: *const TagSet) usize {
        return @popCount(self.low) + self.high.len;
    }

    fn singleton(self: *const TagSet) ?u32 {
        if (self.all or self.count() != 1) return null;
        if (self.low != 0) return @ctz(self.low);
        return self.high[0];
    }

    fn hasKnownValues(self: *const TagSet) bool {
        return !self.all and self.count() != 0;
    }
};

/// Producer facts for one whole LIR value. `constructions` names the finite LIR
/// statements that can construct the value, sorted and without duplicates;
/// projections follow those graph edges on demand. Keeping references instead
/// of recursively copying child facts is essential for recursive values and
/// shared constructor DAGs: their abstract state must be bounded by the finite
/// LIR graph, not by the number of paths through an infinitely unfolding value
/// tree. Only constructions a projection can read through are named: a tag
/// without a payload has nothing to project.
const ValueInfo = struct {
    tags: TagSet = .{},
    constructions: std.ArrayList(LIR.CFStmtId) = .empty,

    fn deinit(self: *ValueInfo, allocator: Allocator) void {
        self.constructions.deinit(allocator);
        self.tags.deinit(allocator);
    }

    fn markAll(self: *ValueInfo, allocator: Allocator) bool {
        var changed = self.tags.markAll(allocator);
        if (self.constructions.items.len != 0) {
            self.constructions.clearAndFree(allocator);
            changed = true;
        }
        return changed;
    }

    fn mergeFrom(self: *ValueInfo, allocator: Allocator, other: *const ValueInfo) Allocator.Error!bool {
        if (self.tags.all) return false;
        if (other.tags.all) return self.markAll(allocator);
        var changed = try self.tags.mergeFrom(allocator, &other.tags);
        if (try self.mergeConstructions(allocator, other.constructions.items)) changed = true;
        return changed;
    }

    fn addConstruction(self: *ValueInfo, allocator: Allocator, construction: LIR.CFStmtId) Allocator.Error!bool {
        if (self.tags.all) return false;
        const items = self.constructions.items;
        const index = std.sort.lowerBound(LIR.CFStmtId, items, construction, compareStmts);
        if (index < items.len and items[index] == construction) return false;
        try self.constructions.insert(allocator, index, construction);
        return true;
    }

    /// Union `other` into this sorted set, merging from the back in place.
    fn mergeConstructions(self: *ValueInfo, allocator: Allocator, other: []const LIR.CFStmtId) Allocator.Error!bool {
        const old_len = self.constructions.items.len;
        var missing: usize = 0;
        {
            var mine: usize = 0;
            for (other) |construction| {
                while (mine < old_len and @backingInt(self.constructions.items[mine]) < @backingInt(construction)) mine += 1;
                if (mine == old_len or self.constructions.items[mine] != construction) missing += 1;
            }
        }
        if (missing == 0) return false;
        try self.constructions.resize(allocator, old_len + missing);
        const items = self.constructions.items;
        var write = items.len;
        var mine = old_len;
        var theirs = other.len;
        while (theirs > 0) {
            const construction = other[theirs - 1];
            if (mine > 0 and @backingInt(items[mine - 1]) >= @backingInt(construction)) {
                if (items[mine - 1] == construction) theirs -= 1;
                mine -= 1;
                write -= 1;
                items[write] = items[mine];
            } else {
                theirs -= 1;
                write -= 1;
                items[write] = construction;
            }
        }
        return true;
    }

    fn compareStmts(key: LIR.CFStmtId, item: LIR.CFStmtId) std.math.Order {
        return std.math.order(@backingInt(key), @backingInt(item));
    }
};

const Pass = struct {
    result: *LirProgram.Result,
    store: *LirStore,
    allocator: Allocator,
    local_info: []ValueInfo,
    proc_returns: []ValueInfo,
    analysis: BodyClone.AnalysisScratch,
    redirects: collections.DenseMap(LIR.CFStmtId, LIR.CFStmtId),
    use_counts: []u32,

    fn init(result: *LirProgram.Result) Allocator.Error!Pass {
        const allocator = result.store.allocator;
        const local_info = try allocator.alloc(ValueInfo, result.store.localCount());
        errdefer allocator.free(local_info);
        @memset(local_info, .{});

        const proc_returns = try allocator.alloc(ValueInfo, result.store.procSpecCount());
        errdefer allocator.free(proc_returns);
        @memset(proc_returns, .{});

        const use_counts = try allocator.alloc(u32, result.store.localCount());
        errdefer allocator.free(use_counts);
        @memset(use_counts, 0);

        return .{
            .result = result,
            .store = &result.store,
            .allocator = allocator,
            .local_info = local_info,
            .proc_returns = proc_returns,
            .analysis = BodyClone.AnalysisScratch.init(allocator),
            .redirects = collections.DenseMap(LIR.CFStmtId, LIR.CFStmtId).init(allocator),
            .use_counts = use_counts,
        };
    }

    fn deinit(self: *Pass) void {
        self.allocator.free(self.use_counts);
        self.redirects.deinit();
        self.analysis.deinit();
        for (self.proc_returns) |*ret| ret.deinit(self.allocator);
        self.allocator.free(self.proc_returns);
        for (self.local_info) |*info| info.deinit(self.allocator);
        self.allocator.free(self.local_info);
    }

    fn run(self: *Pass) Allocator.Error!void {
        try self.seedBoundaries();
        try self.analyze();
        self.collectUseCounts();
        try self.rewriteSwitches();
        try self.removeDeadDiscriminantReads();
        self.patchRedirects();
    }

    fn seedBoundaries(self: *Pass) Allocator.Error!void {
        for (0..self.store.procSpecCount()) |proc_index| {
            const proc = self.store.getProcSpecImmediate(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
            if (proc.body == .none or proc.hosted.get() != null) {
                _ = self.proc_returns[proc_index].markAll(self.allocator);
            }
            const args = self.store.getLocalSpan(proc.args);
            for (0..args.len) |index| {
                const arg = GuardedList.at(args, index);
                _ = self.local_info[@backingInt(arg)].markAll(self.allocator);
            }
        }
    }

    /// Solves the facts one call-graph component at a time, callees first.
    /// Tarjan's algorithm discovers the call graph while it walks each
    /// procedure's body once, and each component is solved as soon as the
    /// search closes it.
    ///
    /// A value a statement sees while a procedure runs comes from a statement
    /// that procedure reaches, from a callee's return, or from a field of a
    /// construction one of those made. Solving a component analyzes every
    /// statement its procedures reach until nothing changes, after all of
    /// their callees outside it are solved, so its facts cover every value
    /// its procedures' runs can see. A statement several procedures reach is
    /// analyzed again with each procedure solved later, which only grows its
    /// facts; facts that cover the earlier procedure's runs stay sound, and
    /// the switch rewrite afterwards reads facts covering every procedure.
    fn analyze(self: *Pass) Allocator.Error!void {
        var arena = std.heap.ArenaAllocator.init(self.allocator);
        defer arena.deinit();
        var search = try Search.init(self, arena.allocator());
        for (0..search.order.len) |root| {
            if (search.order[root] != Search.unvisited) continue;
            try search.visit(@intCast(root));
            while (search.path.items.len > 0) {
                const frame = &search.path.items[search.path.items.len - 1];
                const proc = frame.proc;
                if (frame.next_call < search.call_ranges[proc].end) {
                    const callee = search.calls.items[frame.next_call];
                    frame.next_call += 1;
                    if (search.order[callee] == Search.unvisited) {
                        try search.visit(callee);
                    } else if (search.on_stack.isSet(callee)) {
                        search.low[proc] = @min(search.low[proc], search.order[callee]);
                    }
                    continue;
                }
                _ = search.path.pop();
                if (search.path.items.len > 0) {
                    const caller = search.path.items[search.path.items.len - 1].proc;
                    search.low[caller] = @min(search.low[caller], search.low[proc]);
                }
                if (search.low[proc] == search.order[proc]) try search.solveComponent(proc);
            }
        }
    }

    /// What one statement contributes to the values its target or the
    /// procedure's return can hold; successors are the walker's concern.
    fn analyzeStmt(self: *Pass, proc_id: LIR.LirProcSpecId, stmt_id: LIR.CFStmtId, stmt: LIR.CFStmt) Allocator.Error!bool {
        if (builtin.is_test) analyzed_statements += 1;
        switch (stmt) {
            .assign_ref => |s| return try self.mergeRef(s.target, s.op),
            .assign_call => |s| {
                const callee_index = @backingInt(s.proc);
                if (callee_index >= self.proc_returns.len) tagReachabilityInvariant("callee proc id exceeded proc table");
                return try self.localInfoMut(s.target).mergeFrom(self.allocator, &self.proc_returns[callee_index]);
            },
            .assign_call_erased => |s| return self.localInfoMut(s.target).markAll(self.allocator),
            .assign_struct => |s| return try self.localInfoMut(s.target).addConstruction(self.allocator, stmt_id),
            .assign_tag => |s| {
                const target = self.localInfoMut(s.target);
                var changed = try target.tags.add(self.allocator, s.discriminant);
                if (s.payload != null and try target.addConstruction(self.allocator, stmt_id)) changed = true;
                return changed;
            },
            .set_local => |s| return try self.localInfoMut(s.target).mergeFrom(self.allocator, self.localInfo(s.value)),
            .ret => |s| return try self.proc_returns[@backingInt(proc_id)].mergeFrom(self.allocator, self.localInfo(s.value)),
            // Every other single-target definition can hold any value.
            inline .init_uninitialized,
            .assign_literal,
            .assign_packed_erased_fn,
            .assign_low_level,
            .assign_list,
            => |s| return self.localInfoMut(s.target).markAll(self.allocator),
            .dyn => |s| return if (s.target) |target| self.localInfoMut(target).markAll(self.allocator) else false,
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
            .join,
            .jump,
            .crash,
            => return false,
        }
    }

    fn mergeRef(self: *Pass, target: LIR.LocalId, op: LIR.RefOp) Allocator.Error!bool {
        return switch (op.kind) {
            .local => self.localInfoMut(target).mergeFrom(self.allocator, self.localInfo(op.source)),
            .nominal => self.localInfoMut(target).mergeFrom(self.allocator, self.localInfo(op.source)),
            .list_reinterpret => self.localInfoMut(target).mergeFrom(self.allocator, self.localInfo(op.source)),
            .discriminant => self.localInfoMut(target).tags.mergeFrom(self.allocator, &self.localInfo(op.source).tags),
            .field => self.mergeFieldRead(target, op.source, op.index),
            .tag_payload => self.mergePayloadRead(target, op.source, .{
                .variant = op.tag_discriminant,
                .payload = .some(op.index),
            }),
            .tag_payload_struct => self.mergePayloadRead(target, op.source, .{
                .variant = op.tag_discriminant,
                .payload = .none,
            }),
        };
    }

    fn mergeFieldRead(self: *Pass, target: LIR.LocalId, source: LIR.LocalId, field_index: u32) Allocator.Error!bool {
        const source_info = self.localInfo(source);
        if (source_info.tags.all) return self.localInfoMut(target).markAll(self.allocator);
        return self.mergeFieldFromInfo(target, source_info, field_index);
    }

    fn mergeFieldFromInfo(self: *Pass, target: LIR.LocalId, source: *const ValueInfo, field_index: u32) Allocator.Error!bool {
        if (source.tags.all) return self.localInfoMut(target).markAll(self.allocator);
        var changed = false;
        for (source.constructions.items) |construction| {
            const stmt = self.store.getCFStmtImmediate(construction);
            if (stmt.* != .assign_struct) continue;
            const fields = self.store.getLocalSpan(stmt.assign_struct.fields);
            if (field_index >= fields.len) tagReachabilityInvariant("field projection exceeded its constructor arity");
            const field = GuardedList.at(fields, field_index);
            if (try self.localInfoMut(target).mergeFrom(self.allocator, self.localInfo(field))) changed = true;
        }
        return changed;
    }

    fn mergePayloadRead(self: *Pass, target: LIR.LocalId, source: LIR.LocalId, slot: PayloadSlot) Allocator.Error!bool {
        const source_info = self.localInfo(source);
        if (source_info.tags.all) return self.localInfoMut(target).markAll(self.allocator);
        if (!source_info.tags.contains(slot.variant)) return false;
        var changed = false;
        for (source_info.constructions.items) |construction| {
            const stmt = self.store.getCFStmtImmediate(construction);
            if (stmt.* != .assign_tag or stmt.assign_tag.discriminant != slot.variant) continue;
            const payload = stmt.assign_tag.payload orelse continue;
            if (slot.payload.get()) |field_index| {
                if (try self.mergeFieldFromInfo(target, self.localInfo(payload), field_index)) changed = true;
            } else if (try self.localInfoMut(target).mergeFrom(self.allocator, self.localInfo(payload))) {
                changed = true;
            }
        }
        return changed;
    }

    fn collectUseCounts(self: *Pass) void {
        @memset(self.use_counts, 0);
        for (self.store.getCFStmts()) |stmt| BodyClone.forEachStmtRead(self.store, stmt, self, noteUse);
    }

    fn rewriteSwitches(self: *Pass) Allocator.Error!void {
        var stmt_index: usize = 0;
        while (stmt_index < self.store.cfStmtCount()) : (stmt_index += 1) {
            const stmt_id: LIR.CFStmtId = @fromBackingInt(@intCast(@as(u32, @intCast(stmt_index))));
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .switch_stmt) continue;
            const switch_stmt = stmt.switch_stmt;
            const tags = &self.localInfo(switch_stmt.cond).tags;
            if (!tags.hasKnownValues()) continue;

            if (tags.singleton()) |value| {
                try self.redirects.put(stmt_id, self.targetForDiscriminant(switch_stmt, value));
                continue;
            }

            const branches = self.store.getCFSwitchBranches(switch_stmt.branches);
            var kept = std.ArrayList(LIR.CFSwitchBranch).empty;
            defer kept.deinit(self.allocator);
            for (0..branches.len) |index| {
                const branch = GuardedList.at(branches, index);
                const tag = std.math.cast(u32, branch.value) orelse continue;
                if (tags.contains(tag)) {
                    try kept.append(self.allocator, branch);
                }
            }

            if (kept.items.len == 0) {
                try self.redirects.put(stmt_id, switch_stmt.default_branch);
            } else if (kept.items.len != branches.len) {
                self.store.getCFStmtPtr(stmt_id).* = .{ .switch_stmt = .{
                    .cond = switch_stmt.cond,
                    .branches = try self.store.addCFSwitchBranches(kept.items),
                    .default_branch = switch_stmt.default_branch,
                    .continuation = switch_stmt.continuation,
                } };
            }
        }
    }

    fn targetForDiscriminant(self: *Pass, switch_stmt: anytype, value: u32) LIR.CFStmtId {
        const branches = self.store.getCFSwitchBranches(switch_stmt.branches);
        for (0..branches.len) |index| {
            const branch = GuardedList.at(branches, index);
            if (branch.value == value) return branch.body;
        }
        return switch_stmt.default_branch;
    }

    fn removeDeadDiscriminantReads(self: *Pass) Allocator.Error!void {
        var stmt_index: usize = 0;
        while (stmt_index < self.store.cfStmtCount()) : (stmt_index += 1) {
            const stmt_id: LIR.CFStmtId = @fromBackingInt(@intCast(@as(u32, @intCast(stmt_index))));
            const stmt = self.store.getCFStmtImmediate(stmt_id);
            if (stmt.* != .assign_ref) continue;
            const assign = stmt.assign_ref;
            if (assign.op.kind != .discriminant) continue;
            const next_stmt = self.store.getCFStmtImmediate(assign.next);
            if (next_stmt.* != .switch_stmt) continue;
            const switch_stmt = next_stmt.switch_stmt;
            if (switch_stmt.cond != assign.target) continue;
            if (self.useCount(assign.target) != 1) continue;
            const next = self.resolveRedirect(assign.next);
            if (next != assign.next) try self.redirects.put(stmt_id, next);
        }
    }

    fn patchRedirects(self: *Pass) void {
        if (self.redirects.count() == 0) return;

        for (0..self.store.procSpecCount()) |proc_index| {
            const proc = self.store.getProcSpecPtr(@fromBackingInt(@intCast(@as(u32, @intCast(proc_index)))));
            if (proc.body.get()) |body| proc.body = .some(self.resolveRedirect(body));
            const join_points = self.store.getJoinPointSpanMut(proc.join_points);
            for (0..join_points.len) |index| {
                const join_point = GuardedList.atPtr(join_points, index);
                join_point.body = self.resolveRedirect(join_point.body);
            }
        }

        for (0..self.store.cfStmtCount()) |stmt_index| {
            BodyClone.redirectSuccessors(self.store, @fromBackingInt(@intCast(@as(u32, @intCast(stmt_index)))), self, resolveRedirect);
        }
    }

    fn resolveRedirect(self: *Pass, stmt: LIR.CFStmtId) LIR.CFStmtId {
        var current = stmt;
        var steps: usize = 0;
        while (self.redirects.get(current)) |next| {
            current = next;
            steps += 1;
            if (steps > self.redirects.count()) tagReachabilityInvariant("redirect cycle detected");
        }
        return current;
    }

    fn localInfo(self: *const Pass, local: LIR.LocalId) *const ValueInfo {
        return &self.local_info[@backingInt(local)];
    }

    fn localInfoMut(self: *Pass, local: LIR.LocalId) *ValueInfo {
        return &self.local_info[@backingInt(local)];
    }

    fn noteUse(self: *Pass, local: LIR.LocalId) void {
        self.use_counts[@backingInt(local)] += 1;
    }

    fn useCount(self: *Pass, local: LIR.LocalId) u32 {
        return self.use_counts[@backingInt(local)];
    }
};

/// Tarjan's strongly-connected-components search over the call graph, which
/// it discovers by walking each procedure's body when the search first
/// reaches the procedure.
const Search = struct {
    const unvisited = std.math.maxInt(u32);

    /// A half-open range of `stmts` or `calls`.
    const Range = struct {
        start: u32,
        end: u32,
    };

    /// A procedure on the search path, with the position in `calls` of the
    /// next callee to search from it.
    const Frame = struct {
        proc: u32,
        next_call: u32,
    };

    pass: *Pass,
    scratch: Allocator,
    /// Search order of each procedure, `unvisited` until the search reaches it.
    order: []u32,
    /// The lowest search order reachable from each procedure through
    /// procedures still on the component stack.
    low: []u32,
    on_stack: std.bit_set.DynamicBitSetUnmanaged,
    /// Each visited procedure's reachable statements and callees, as ranges
    /// of `stmts` and `calls`.
    stmt_ranges: []Range,
    call_ranges: []Range,
    stmts: std.ArrayList(LIR.CFStmtId) = .empty,
    calls: std.ArrayList(u32) = .empty,
    component_stack: std.ArrayList(u32) = .empty,
    /// The procedures on the search path, each with its next callee.
    path: std.ArrayList(Frame) = .empty,
    next_order: u32 = 0,

    fn init(pass: *Pass, scratch: Allocator) Allocator.Error!Search {
        const proc_count = pass.store.procSpecCount();
        const order = try scratch.alloc(u32, proc_count);
        @memset(order, unvisited);
        return .{
            .pass = pass,
            .scratch = scratch,
            .order = order,
            .low = try scratch.alloc(u32, proc_count),
            .on_stack = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(scratch, proc_count),
            .stmt_ranges = try scratch.alloc(Range, proc_count),
            .call_ranges = try scratch.alloc(Range, proc_count),
        };
    }

    /// Opens a procedure in the search: walks its body once, recording its
    /// reachable statements and its callees, and pushes it on the search
    /// path and the component stack.
    fn visit(self: *Search, proc: u32) Allocator.Error!void {
        const store = self.pass.store;
        self.order[proc] = self.next_order;
        self.low[proc] = self.next_order;
        self.next_order += 1;
        self.on_stack.set(proc);
        try self.component_stack.append(self.scratch, proc);

        const stmt_start: u32 = @intCast(self.stmts.items.len);
        const call_start: u32 = @intCast(self.calls.items.len);
        if (store.getProcSpecImmediate(@fromBackingInt(proc)).body.get()) |body| {
            var walk = try BodyClone.ReachableStmts.initWithScratch(store, body, &self.pass.analysis);
            defer walk.deinit();
            while (try walk.next()) |stmt| {
                try self.stmts.append(self.scratch, stmt);
                const stmt_value = store.getCFStmtImmediate(stmt);
                if (stmt_value.* != .assign_call) continue;
                const callee = @backingInt(stmt_value.assign_call.proc);
                if (callee >= self.order.len) tagReachabilityInvariant("callee proc id exceeded proc table");
                try self.calls.append(self.scratch, callee);
            }
        }
        self.stmt_ranges[proc] = .{ .start = stmt_start, .end = @intCast(self.stmts.items.len) };
        self.call_ranges[proc] = .{ .start = call_start, .end = @intCast(self.calls.items.len) };
        try self.path.append(self.scratch, .{ .proc = proc, .next_call = call_start });
    }

    /// Solves the component `root` closes: the procedures above it on the
    /// component stack, whose callees outside the component are all solved.
    fn solveComponent(self: *Search, root: u32) Allocator.Error!void {
        var first = self.component_stack.items.len;
        while (true) {
            first -= 1;
            self.on_stack.unset(self.component_stack.items[first]);
            if (self.component_stack.items[first] == root) break;
        }
        const members = self.component_stack.items[first..];
        var changed = true;
        while (changed) {
            changed = false;
            for (members) |member| {
                const proc_id: LIR.LirProcSpecId = @fromBackingInt(member);
                const range = self.stmt_ranges[member];
                for (self.stmts.items[range.start..range.end]) |stmt| {
                    if (try self.pass.analyzeStmt(proc_id, stmt, self.pass.store.getCFStmt(stmt))) changed = true;
                }
            }
        }
        self.component_stack.shrinkRetainingCapacity(first);
    }
};

fn tagReachabilityInvariant(comptime message: []const u8) noreturn {
    base.invariant("tag reachability invariant violated: {s}", .{message});
}

test "tag reachability declarations are referenced" {
    std.testing.refAllDecls(@This());
}

const testing = std.testing;
const layout = @import("layout");

const TestProgram = struct {
    result: LirProgram.Result,
    inner_layout: layout.Idx,
    outer_layout: layout.Idx,

    fn init(allocator: Allocator) Allocator.Error!TestProgram {
        var result = try LirProgram.Result.init(allocator, .u64);
        errdefer result.deinit();
        const inner_layout = layout.Idx.bool;
        const outer_layout = try result.layouts.putTagUnion(&[_]layout.Idx{ inner_layout, .zst });
        return .{
            .result = result,
            .inner_layout = inner_layout,
            .outer_layout = outer_layout,
        };
    }

    fn deinit(self: *TestProgram) void {
        self.result.deinit();
    }

    fn local(self: *TestProgram, layout_idx: layout.Idx) Allocator.Error!LIR.LocalId {
        return try self.result.store.addLocal(.{ .layout_idx = layout_idx });
    }
};

test "tag reachability bypasses call result and direct payload switches" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    const callee_inner = try f.local(f.inner_layout);
    const callee_ret = try f.local(f.outer_layout);
    const callee_ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = callee_ret } }, .test_fixture);
    const callee_assign_ret = try store.addCFStmt(.{ .assign_tag = .{
        .target = callee_ret,
        .variant_index = 0,
        .discriminant = 0,
        .payload = callee_inner,
        .next = callee_ret_stmt,
    } }, .test_fixture);
    const callee_body = try store.addCFStmt(.{ .assign_tag = .{
        .target = callee_inner,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = callee_assign_ret,
    } }, .test_fixture);
    const callee = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(8),
        .args = LIR.LocalSpan.empty(),
        .body = .some(callee_body),
        .ret_layout = f.outer_layout,
    }, .none);

    const caller_ret = try f.local(f.inner_layout);
    const call_result = try f.local(f.outer_layout);
    const outer_disc = try f.local(.u16);
    const payload = try f.local(f.inner_layout);
    const inner_disc = try f.local(.u16);

    const success = try store.addCFStmt(.{ .ret = .{ .value = caller_ret } }, .test_fixture);
    const bad_outer = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const bad_inner = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const inner_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = inner_disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 0, .body = bad_inner }}),
        .default_branch = success,
    } }, .test_fixture);
    const inner_disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = inner_disc,
        .op = .discriminant(payload),
        .next = inner_switch,
    } }, .test_fixture);
    const read_payload = try store.addCFStmt(.{ .assign_ref = .{
        .target = payload,
        .op = .tagPayloadStruct(call_result, 0, 0),
        .next = inner_disc_read,
    } }, .test_fixture);
    const outer_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = outer_disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = bad_outer }}),
        .default_branch = read_payload,
    } }, .test_fixture);
    const outer_disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = outer_disc,
        .op = .discriminant(call_result),
        .next = outer_switch,
    } }, .test_fixture);
    const caller_body = try store.addCFStmt(.{ .assign_call = .{
        .target = call_result,
        .proc = callee,
        .args = LIR.LocalSpan.empty(),
        .next = outer_disc_read,
    } }, .test_fixture);
    const caller = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(2),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = try store.addLocalSpan(&[_]LIR.LocalId{caller_ret}),
        .body = .some(caller_body),
        .ret_layout = f.inner_layout,
    }, .none);
    try f.result.root_procs.append(testing.allocator, caller);

    try run(&f.result);

    const call_stmt = store.getCFStmtImmediate(caller_body).assign_call;
    try testing.expectEqual(read_payload, call_stmt.next);

    const payload_stmt = store.getCFStmtImmediate(read_payload).assign_ref;
    try testing.expectEqual(success, payload_stmt.next);
}

test "tag reachability tracks per-payload tags through payload structs" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    const pair_layout = try f.result.layouts.putStructFields(&[_]layout.StructField{
        .{ .index = 0, .layout = f.inner_layout },
        .{ .index = 1, .layout = f.inner_layout },
    });
    const outer_layout = try f.result.layouts.putTagUnion(&[_]layout.Idx{pair_layout});

    const first = try f.local(f.inner_layout);
    const second = try f.local(f.inner_layout);
    const pair = try f.local(pair_layout);
    const callee_ret = try f.local(outer_layout);
    const callee_ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = callee_ret } }, .test_fixture);
    const callee_assign_ret = try store.addCFStmt(.{ .assign_tag = .{
        .target = callee_ret,
        .variant_index = 0,
        .discriminant = 0,
        .payload = pair,
        .next = callee_ret_stmt,
    } }, .test_fixture);
    const fields = try store.addLocalSpan(&[_]LIR.LocalId{ first, second });
    const assign_pair = try store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = fields,
        .next = callee_assign_ret,
    } }, .test_fixture);
    const assign_second = try store.addCFStmt(.{ .assign_tag = .{
        .target = second,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = assign_pair,
    } }, .test_fixture);
    const callee_body = try store.addCFStmt(.{ .assign_tag = .{
        .target = first,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = assign_second,
    } }, .test_fixture);
    const callee = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(4),
        .identity = LIR.ProcIdentity.forTest(7),
        .args = LIR.LocalSpan.empty(),
        .body = .some(callee_body),
        .ret_layout = outer_layout,
    }, .none);

    const call_result = try f.local(outer_layout);
    const payload = try f.local(f.inner_layout);
    const disc = try f.local(.u16);
    const success = try store.addCFStmt(.{ .ret = .{ .value = payload } }, .test_fixture);
    const bad = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const switch_stmt = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 0, .body = bad }}),
        .default_branch = success,
    } }, .test_fixture);
    const disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(payload),
        .next = switch_stmt,
    } }, .test_fixture);
    const read_payload = try store.addCFStmt(.{ .assign_ref = .{
        .target = payload,
        .op = .tagPayload(call_result, 1, 0, 0),
        .next = disc_read,
    } }, .test_fixture);
    const caller_body = try store.addCFStmt(.{ .assign_call = .{
        .target = call_result,
        .proc = callee,
        .args = LIR.LocalSpan.empty(),
        .next = read_payload,
    } }, .test_fixture);
    const caller = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(5),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = LIR.LocalSpan.empty(),
        .body = .some(caller_body),
        .ret_layout = f.inner_layout,
    }, .none);
    try f.result.root_procs.append(testing.allocator, caller);

    try run(&f.result);

    const payload_stmt = store.getCFStmtImmediate(read_payload).assign_ref;
    try testing.expectEqual(success, payload_stmt.next);
}

test "tag reachability preserves nested tag variants extracted across a loop join" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    const wrapper_layout = try f.result.layouts.putStructFields(&[_]layout.StructField{
        .{ .index = 0, .layout = f.inner_layout },
    });
    const pair_layout = try f.result.layouts.putStructFields(&[_]layout.StructField{
        .{ .index = 0, .layout = .zst },
        .{ .index = 1, .layout = wrapper_layout },
    });
    const step_layout = try f.result.layouts.putTagUnion(&[_]layout.Idx{pair_layout});

    const initial_tag = try f.local(f.inner_layout);
    const initial_wrapper = try f.local(wrapper_layout);
    const loop_slot = try f.local(wrapper_layout);
    const successor_tag = try f.local(f.inner_layout);
    const successor_wrapper = try f.local(wrapper_layout);
    const item = try f.local(.zst);
    const pair = try f.local(pair_layout);
    const step = try f.local(step_layout);
    const extracted_pair = try f.local(pair_layout);
    const extracted_wrapper = try f.local(wrapper_layout);
    const loop_inner = try f.local(f.inner_layout);
    const disc = try f.local(.u16);

    const branch_zero = try store.addCFStmt(.{ .ret = .{ .value = loop_inner } }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .ret = .{ .value = loop_inner } }, .test_fixture);
    const bad_default = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const switch_stmt = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 0, .body = branch_zero },
            .{ .value = 1, .body = branch_one },
        }),
        .default_branch = bad_default,
    } }, .test_fixture);
    const disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(loop_inner),
        .next = switch_stmt,
    } }, .test_fixture);
    const read_loop_inner = try store.addCFStmt(.{ .assign_ref = .{
        .target = loop_inner,
        .op = .field(loop_slot, 0),
        .next = disc_read,
    } }, .test_fixture);
    const merge_successor = try store.addCFStmt(.{ .set_local = .{
        .target = loop_slot,
        .value = extracted_wrapper,
        .mode = .replace_existing,
        .next = read_loop_inner,
    } }, .test_fixture);
    const read_successor = try store.addCFStmt(.{ .assign_ref = .{
        .target = extracted_wrapper,
        .op = .field(extracted_pair, 1),
        .next = merge_successor,
    } }, .test_fixture);
    const read_step_payload = try store.addCFStmt(.{ .assign_ref = .{
        .target = extracted_pair,
        .op = .tagPayloadStruct(step, 0, 0),
        .next = read_successor,
    } }, .test_fixture);
    const assign_step = try store.addCFStmt(.{ .assign_tag = .{
        .target = step,
        .variant_index = 0,
        .discriminant = 0,
        .payload = pair,
        .next = read_step_payload,
    } }, .test_fixture);
    const assign_pair = try store.addCFStmt(.{ .assign_struct = .{
        .target = pair,
        .fields = try store.addLocalSpan(&[_]LIR.LocalId{ item, successor_wrapper }),
        .next = assign_step,
    } }, .test_fixture);
    const assign_successor_wrapper = try store.addCFStmt(.{ .assign_struct = .{
        .target = successor_wrapper,
        .fields = try store.addLocalSpan(&[_]LIR.LocalId{successor_tag}),
        .next = assign_pair,
    } }, .test_fixture);
    const assign_successor_tag = try store.addCFStmt(.{ .assign_tag = .{
        .target = successor_tag,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = assign_successor_wrapper,
    } }, .test_fixture);
    const seed_loop_slot = try store.addCFStmt(.{ .set_local = .{
        .target = loop_slot,
        .value = initial_wrapper,
        .mode = .initialize_join_param,
        .next = assign_successor_tag,
    } }, .test_fixture);
    const assign_initial_wrapper = try store.addCFStmt(.{ .assign_struct = .{
        .target = initial_wrapper,
        .fields = try store.addLocalSpan(&[_]LIR.LocalId{initial_tag}),
        .next = seed_loop_slot,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_tag = .{
        .target = initial_tag,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = assign_initial_wrapper,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(11),
        .identity = LIR.ProcIdentity.forTest(6),
        .args = LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = f.inner_layout,
    }, .none);
    try f.result.root_procs.append(testing.allocator, proc);

    try run(&f.result);

    try testing.expectEqual(disc_read, store.getCFStmtImmediate(read_loop_inner).assign_ref.next);
    const branches = store.getCFSwitchBranches(store.getCFStmtImmediate(switch_stmt).switch_stmt.branches);
    try testing.expectEqual(@as(usize, 2), branches.len);
}

test "tag reachability removes impossible explicit branches from multi-value sets" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    const local = try f.local(f.inner_layout);
    const disc = try f.local(.u16);
    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .ret = .{ .value = local } }, .test_fixture);
    const branch_two = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const switch_stmt = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 0, .body = branch_zero },
            .{ .value = 2, .body = branch_two },
        }),
        .default_branch = ret_stmt,
    } }, .test_fixture);
    const disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(local),
        .next = switch_stmt,
    } }, .test_fixture);
    const assign_one = try store.addCFStmt(.{ .assign_tag = .{
        .target = local,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = disc_read,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_tag = .{
        .target = local,
        .variant_index = 0,
        .discriminant = 0,
        .payload = null,
        .next = assign_one,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(3),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = f.inner_layout,
    }, .none);
    try f.result.root_procs.append(testing.allocator, proc);

    try run(&f.result);

    const rewritten = store.getCFStmtImmediate(switch_stmt).switch_stmt;
    const branches = store.getCFSwitchBranches(rewritten.branches);
    try testing.expectEqual(@as(usize, 1), branches.len);
    try testing.expectEqual(@as(u64, 0), GuardedList.at(branches, 0).value);
}

test "tag reachability keeps unrelated live discriminant reads" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    const source = try f.local(f.outer_layout);
    const other = try f.local(f.outer_layout);
    const disc = try f.local(.u16);
    const other_disc = try f.local(.u16);

    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = disc } }, .test_fixture);
    const bad = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const other_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = other_disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 1, .body = ret_stmt }}),
        .default_branch = bad,
    } }, .test_fixture);
    const disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(source),
        .next = other_switch,
    } }, .test_fixture);
    const other_disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = other_disc,
        .op = .discriminant(other),
        .next = disc_read,
    } }, .test_fixture);
    const assign_other = try store.addCFStmt(.{ .assign_tag = .{
        .target = other,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = other_disc_read,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_tag = .{
        .target = source,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = assign_other,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(6),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = .u16,
    }, .none);
    try f.result.root_procs.append(testing.allocator, proc);

    try run(&f.result);

    const other_disc_stmt = store.getCFStmtImmediate(other_disc_read).assign_ref;
    try testing.expectEqual(disc_read, other_disc_stmt.next);

    const disc_stmt = store.getCFStmtImmediate(disc_read).assign_ref;
    try testing.expectEqual(ret_stmt, disc_stmt.next);
}

test "tag reachability retains branches for arg-derived tags" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    const arg = try f.local(f.outer_layout);
    const disc = try f.local(.u16);

    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = arg } }, .test_fixture);
    const branch_zero = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const branch_one = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const switch_stmt = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 0, .body = branch_zero },
            .{ .value = 1, .body = branch_one },
        }),
        .default_branch = ret_stmt,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(arg),
        .next = switch_stmt,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(7),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = try store.addLocalSpan(&[_]LIR.LocalId{arg}),
        .body = .some(body),
        .ret_layout = f.outer_layout,
    }, .none);
    try f.result.root_procs.append(testing.allocator, proc);

    try run(&f.result);

    const read_stmt = store.getCFStmtImmediate(body).assign_ref;
    try testing.expectEqual(switch_stmt, read_stmt.next);

    const rewritten = store.getCFStmtImmediate(switch_stmt).switch_stmt;
    const branches = store.getCFSwitchBranches(rewritten.branches);
    try testing.expectEqual(@as(usize, 2), branches.len);
}

test "tag reachability retains branches for hosted call results" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    const hosted = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(8),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = LIR.LocalSpan.empty(),
        .body = .none,
        .ret_layout = f.outer_layout,
        .hosted = .some(.{
            .symbol = try store.insertString("roc_test_hosted"),
            .dispatch_index = 0,
        }),
    }, .none);

    const result = try f.local(f.outer_layout);
    const disc = try f.local(.u16);

    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const bad = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const switch_stmt = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 0, .body = bad }}),
        .default_branch = ret_stmt,
    } }, .test_fixture);
    const disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(result),
        .next = switch_stmt,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_call = .{
        .target = result,
        .proc = hosted,
        .args = LIR.LocalSpan.empty(),
        .next = disc_read,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(9),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = LIR.LocalSpan.empty(),
        .body = .some(body),
        .ret_layout = f.outer_layout,
    }, .none);
    try f.result.root_procs.append(testing.allocator, proc);

    try run(&f.result);

    const call_stmt = store.getCFStmtImmediate(body).assign_call;
    try testing.expectEqual(disc_read, call_stmt.next);

    const read_stmt = store.getCFStmtImmediate(disc_read).assign_ref;
    try testing.expectEqual(switch_stmt, read_stmt.next);
}

test "tag reachability retains branches for erased call results" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    const closure = try f.local(f.outer_layout);
    const result = try f.local(f.outer_layout);
    const disc = try f.local(.u16);
    const arg_plan = try store.internErasedCallArgsPlan(&f.result.layouts, &.{});

    const ret_stmt = try store.addCFStmt(.{ .ret = .{ .value = result } }, .test_fixture);
    const bad = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const switch_stmt = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 0, .body = bad }}),
        .default_branch = ret_stmt,
    } }, .test_fixture);
    const disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(result),
        .next = switch_stmt,
    } }, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_call_erased = .{
        .target = result,
        .data = try store.addStmtRow(LIR.ErasedCallData, .{
            .closure = closure,
            .args = LIR.LocalSpan.empty(),
            .arg_plan = arg_plan,
        }),
        .next = disc_read,
    } }, .test_fixture);
    const proc = try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(10),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&[_]LIR.LocalId{closure}),
        .body = .some(body),
        .ret_layout = f.outer_layout,
    }, .none);
    try f.result.root_procs.append(testing.allocator, proc);

    try run(&f.result);

    const call_stmt = store.getCFStmtImmediate(body).assign_call_erased;
    try testing.expectEqual(disc_read, call_stmt.next);

    const read_stmt = store.getCFStmtImmediate(disc_read).assign_ref;
    try testing.expectEqual(switch_stmt, read_stmt.next);
}

test "tag reachability keeps branches a statement shared by two procedures reaches from either" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    // Both procedures define `value` and then run the same statements, which
    // switch on its discriminant. The first procedure's search closes before
    // the second procedure defines the other variant.
    const value = try f.local(f.outer_layout);
    const disc = try f.local(.u16);
    const zero_ret = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const other_ret = try store.addCFStmt(.{ .ret = .{ .value = value } }, .test_fixture);
    const switch_stmt = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 0, .body = zero_ret }}),
        .default_branch = other_ret,
    } }, .test_fixture);
    const disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(value),
        .next = switch_stmt,
    } }, .test_fixture);

    var bodies: [2]LIR.CFStmtId = undefined;
    for (&bodies, 0..) |*body, index| {
        const discriminant: u16 = @intCast(index);
        body.* = try store.addCFStmt(.{ .assign_tag = .{
            .target = value,
            .variant_index = discriminant,
            .discriminant = discriminant,
            .payload = null,
            .next = disc_read,
        } }, .test_fixture);
        const proc = try store.addProcSpec(.{
            .name = LIR.Symbol.fromRaw(@intCast(index + 1)),
            .identity = LIR.ProcIdentity.forTest(@intCast(index + 1)),
            .args = LIR.LocalSpan.empty(),
            .body = .some(body.*),
            .ret_layout = f.outer_layout,
        }, .none);
        try f.result.root_procs.append(testing.allocator, proc);
    }

    try run(&f.result);

    for (bodies) |body| try testing.expectEqual(disc_read, store.getCFStmtImmediate(body).assign_tag.next);
    try testing.expectEqual(switch_stmt, store.getCFStmtImmediate(disc_read).assign_ref.next);
    const kept = store.getCFStmtImmediate(switch_stmt).switch_stmt;
    try testing.expectEqual(other_ret, kept.default_branch);
    try testing.expectEqual(@as(usize, 1), store.getCFSwitchBranches(kept.branches).len);
}

test "tag reachability solves mutually recursive procedures to a fixpoint" {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;
    // The three procedures take the next ids in order, and the first two
    // name each other before both exist.
    const next_proc: u32 = @intCast(store.procSpecCount());
    const caller_id: LIR.LirProcSpecId = @fromBackingInt(next_proc);
    const first_id: LIR.LirProcSpecId = @fromBackingInt(next_proc + 1);
    const second_id: LIR.LirProcSpecId = @fromBackingInt(next_proc + 2);

    // The caller switches on the first procedure's result. The first
    // procedure returns the second's result; the second returns either the
    // first's result or a constructed variant 1, so the pair can return only
    // variant 1, and only after facts flow around the cycle.
    const call_result = try f.local(f.outer_layout);
    const disc = try f.local(.u16);
    const ok = try store.addCFStmt(.{ .ret = .{ .value = call_result } }, .test_fixture);
    const bad = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const bad_default = try store.addCFStmt(.{ .runtime_error = {} }, .test_fixture);
    const caller_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = disc,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{
            .{ .value = 0, .body = bad },
            .{ .value = 1, .body = ok },
        }),
        .default_branch = bad_default,
    } }, .test_fixture);
    const disc_read = try store.addCFStmt(.{ .assign_ref = .{
        .target = disc,
        .op = .discriminant(call_result),
        .next = caller_switch,
    } }, .test_fixture);
    const caller_sel = try f.local(.u16);
    const caller_body = try store.addCFStmt(.{ .assign_call = .{
        .target = call_result,
        .proc = first_id,
        .args = try store.addLocalSpan(&[_]LIR.LocalId{caller_sel}),
        .next = disc_read,
    } }, .test_fixture);
    try testing.expectEqual(caller_id, try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(1),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&[_]LIR.LocalId{caller_sel}),
        .body = .some(caller_body),
        .ret_layout = f.outer_layout,
    }, .none));
    try f.result.root_procs.append(testing.allocator, caller_id);

    const first_sel = try f.local(.u16);
    const first_result = try f.local(f.outer_layout);
    const first_ret = try store.addCFStmt(.{ .ret = .{ .value = first_result } }, .test_fixture);
    const first_body = try store.addCFStmt(.{ .assign_call = .{
        .target = first_result,
        .proc = second_id,
        .args = try store.addLocalSpan(&[_]LIR.LocalId{first_sel}),
        .next = first_ret,
    } }, .test_fixture);
    try testing.expectEqual(first_id, try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(2),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = try store.addLocalSpan(&[_]LIR.LocalId{first_sel}),
        .body = .some(first_body),
        .ret_layout = f.outer_layout,
    }, .none));

    const second_sel = try f.local(.u16);
    const recursive_result = try f.local(f.outer_layout);
    const constructed = try f.local(f.outer_layout);
    const recursive_ret = try store.addCFStmt(.{ .ret = .{ .value = recursive_result } }, .test_fixture);
    const recurse = try store.addCFStmt(.{ .assign_call = .{
        .target = recursive_result,
        .proc = first_id,
        .args = try store.addLocalSpan(&[_]LIR.LocalId{second_sel}),
        .next = recursive_ret,
    } }, .test_fixture);
    const constructed_ret = try store.addCFStmt(.{ .ret = .{ .value = constructed } }, .test_fixture);
    const construct = try store.addCFStmt(.{ .assign_tag = .{
        .target = constructed,
        .variant_index = 1,
        .discriminant = 1,
        .payload = null,
        .next = constructed_ret,
    } }, .test_fixture);
    const second_body = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = second_sel,
        .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 0, .body = recurse }}),
        .default_branch = construct,
    } }, .test_fixture);
    try testing.expectEqual(second_id, try store.addProcSpec(.{
        .name = LIR.Symbol.fromRaw(3),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = try store.addLocalSpan(&[_]LIR.LocalId{second_sel}),
        .body = .some(second_body),
        .ret_layout = f.outer_layout,
    }, .none));

    try run(&f.result);

    try testing.expectEqual(ok, store.getCFStmtImmediate(caller_body).assign_call.next);
    const second_switch = store.getCFStmtImmediate(second_body).switch_stmt;
    try testing.expectEqual(construct, second_switch.default_branch);
    try testing.expectEqual(@as(usize, 1), store.getCFSwitchBranches(second_switch.branches).len);
}

/// Build a call chain `proc 0 -> proc 1 -> ... -> proc (depth - 1)` with
/// callers allocated before callees, as demand-driven lowering does. The leaf
/// returns a constructed tag. With `construct_each_hop` set, every other proc
/// also constructs a tag of its own and returns either it or its callee's
/// result, like a chain of `Try`-returning helpers. Returns the number of
/// statement analyses `run` performed.
fn analyzedStatementsForCallChain(depth: u32, construct_each_hop: bool) (Allocator.Error || error{TestExpectedEqual})!usize {
    var f = try TestProgram.init(testing.allocator);
    defer f.deinit();
    const store = &f.result.store;

    var proc_index: u32 = 0;
    while (proc_index < depth) : (proc_index += 1) {
        const call_result = try f.local(f.outer_layout);
        const return_call_result = try store.addCFStmt(.{ .ret = .{ .value = call_result } }, .test_fixture);
        const body = if (proc_index + 1 == depth)
            try store.addCFStmt(.{ .assign_tag = .{
                .target = call_result,
                .variant_index = 1,
                .discriminant = 1,
                .payload = null,
                .next = return_call_result,
            } }, .test_fixture)
        else body: {
            const after_call = if (construct_each_hop) after_call: {
                const constructed = try f.local(f.outer_layout);
                const selector = try f.local(.u16);
                const return_constructed = try store.addCFStmt(.{ .ret = .{ .value = constructed } }, .test_fixture);
                const choose = try store.addCFStmt(.{ .switch_stmt = .{
                    .cond = selector,
                    .branches = try store.addCFSwitchBranches(&[_]LIR.CFSwitchBranch{.{ .value = 0, .body = return_call_result }}),
                    .default_branch = return_constructed,
                } }, .test_fixture);
                break :after_call try store.addCFStmt(.{ .assign_tag = .{
                    .target = constructed,
                    .variant_index = 0,
                    .discriminant = 0,
                    .payload = null,
                    .next = choose,
                } }, .test_fixture);
            } else return_call_result;
            break :body try store.addCFStmt(.{ .assign_call = .{
                .target = call_result,
                .proc = @fromBackingInt(proc_index + 1),
                .args = LIR.LocalSpan.empty(),
                .next = after_call,
            } }, .test_fixture);
        };
        const proc = try store.addProcSpec(.{
            .name = LIR.Symbol.fromRaw(proc_index + 1),
            .identity = LIR.ProcIdentity.forTest(proc_index + 1),
            .args = LIR.LocalSpan.empty(),
            .body = .some(body),
            .ret_layout = f.outer_layout,
        }, .none);
        try testing.expectEqual(proc_index, @backingInt(proc));
        if (proc_index == 0) try f.result.root_procs.append(testing.allocator, proc);
    }

    const before = analyzed_statements;
    try run(&f.result);
    return analyzed_statements - before;
}

fn expectLinearCallChainAnalysis(construct_each_hop: bool) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    const small = try analyzedStatementsForCallChain(32, construct_each_hop);
    const medium = try analyzedStatementsForCallChain(64, construct_each_hop);
    const large = try analyzedStatementsForCallChain(128, construct_each_hop);
    // Doubling the depth of an acyclic call chain adds a proportional number
    // of statements, so the analysis work may grow by at most about as much
    // again. A pass that propagates return facts one call hop per
    // whole-program sweep does quadratic work here.
    try testing.expect(medium > small);
    try testing.expect(large - medium <= 2 * (medium - small));
}

// repro for https://github.com/roc-lang/roc/issues/13440
test "tag reachability analyzes a pure call chain in linear work" {
    try expectLinearCallChainAnalysis(false);
}

// repro for https://github.com/roc-lang/roc/issues/13440
test "tag reachability analyzes a tag-returning call chain in linear work" {
    try expectLinearCallChainAnalysis(true);
}
