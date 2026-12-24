//! Keeps a proven answer to `list_owned_unique` from selecting code that
//! assumes more than the proof gives.
//!
//! At runtime `list_owned_unique` answers one only for a list that alone owns
//! an allocation that is not a seamless slice. Two passes answer it one from
//! a proof instead: ARC, when the list was born unique and nothing has
//! retained it since, and loop versioning, when the owned flag the loop
//! carries for the list is one. Both prove only that the list is the only
//! reference to the items in its window. A unique seamless slice and a list
//! that holds no allocation satisfy that, and the runtime check answers zero
//! for both.
//!
//! The answer chooses which code runs, so a proven one may stand in for the
//! runtime check only where no code it can reach needs the difference. That
//! is decided here from explicit data: `ProcGate` builds a procedure-wide
//! equivalence relation over locals that may hold the same value or share an
//! allocation, and rejects the proven answer when the queried list's class
//! reaches an operation with a `whole_allocation` ownership assumption
//! (`LowLevel.listOwnershipAssumption`)—either directly in the procedure,
//! or through a direct `assign_call` into a callee parameter summarized by
//! `CalleeSummary`.
//!
//! A local may hold the queried list when a statement can store the list, or
//! a value that holds it, in that local: a reference to it or into it, a
//! low-level operation whose result may hold that operand
//! (`LowLevel.resultMayHoldArgMask` or its `RcEffect`) or that stores into
//! an operand (`args_stored_into`, such as `ptr_store`), a direct call that
//! may return an argument, a dynamic operation's value operands (excluding
//! type/descriptor metadata), a container built from it, and a write of it
//! into a local or a join parameter. Each such relation is followed in both
//! directions, so a list the query reads through a view reaches every other
//! use of the local it views. The search covers the whole procedure
//! regardless of control flow, so a value that leaves the arm the answer
//! selected and merges with the other arm's value at a join is still
//! followed.
//!
//! Across direct `assign_call` boundaries, `CalleeSummary` runs a bottom-up
//! Tarjan SCC summary over the call graph to compute whether each parameter
//! of each procedure may reach a `whole_allocation` operation inside the
//! callee or its callees. A callee that uses only `.window` operations (such
//! as `sort_impl` calling `sort_direct` or `quadsort`) keeps its callers'
//! queries admitted, while a callee that calls `list_set_len_unsafe` on an
//! argument (such as `dict_remove_vacated_bucket_data` called by
//! `Dict.update`) refuses queries reaching that argument. Erased calls
//! (`assign_call_erased`, `DynOp.call_erased`) link their arguments and
//! closure to their target inside the caller; an erased closure cannot run
//! `list_set_len_unsafe` on an unguarded argument without its own runtime
//! check.
//!
//! Operations that assume spare capacity or a retypable allocation do not
//! count: an answer about ownership says nothing about room past the length
//! or about item layouts, so no code can rest those assumptions on it, and
//! the checks that do establish them (`list_slack_unique`,
//! `list_map_can_reuse`) are never answered from a proof. The check is
//! conservative otherwise: a length cut that some other check guards still
//! keeps a proven answer away if the queried list can reach it, and the
//! runtime check then decides, which is always correct.

const std = @import("std");
const invariant = @import("base").invariant;
const collections = @import("collections");
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const LIR = core.LIR;
const LirStore = core.LirStore;
const GuardedList = LirStore.GuardedList;
const CFStmtId = LIR.CFStmtId;
const LocalId = LIR.LocalId;
const LirProcSpecId = LIR.LirProcSpecId;

/// Bottom-up call-graph summary recording which procedure parameters may reach
/// a `whole_allocation` operation (either in the callee itself or transitively
/// through direct `assign_call` edges).
pub const CalleeSummary = struct {
    /// Length `proc_count + 1` (or 0 when `proc_count == 0`). Procedure `p`
    /// owns `param_reaches_whole` bits `param_offsets[p] .. param_offsets[p + 1]`.
    param_offsets: []u32 = &.{},
    param_reaches_whole: std.bit_set.DynamicBitSetUnmanaged = .{},
    /// True when at least one procedure in the store contains a reachable
    /// `whole_allocation` operation; when false, no query in any procedure
    /// can reach one.
    any_whole_alloc: bool = false,

    pub const empty: CalleeSummary = .{};

    pub fn init(store: *const LirStore, allocator: Allocator) Allocator.Error!CalleeSummary {
        const proc_count = store.procSpecCount();
        if (proc_count == 0) return .empty;

        const param_offsets = try allocator.alloc(u32, proc_count + 1);
        errdefer allocator.free(param_offsets);
        param_offsets[0] = 0;
        for (0..proc_count) |proc_index| {
            const proc_id: LirProcSpecId = @fromBackingInt(@intCast(@as(u32, @intCast(proc_index))));
            const arg_len = GuardedList.borrowLen(store.getLocalSpan(store.getProcSpecImmediate(proc_id).args));
            param_offsets[proc_index + 1] = param_offsets[proc_index] + @as(u32, @intCast(arg_len));
        }

        const total_params: usize = param_offsets[proc_count];
        var param_reaches_whole = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(allocator, total_params);
        errdefer param_reaches_whole.deinit(allocator);

        var summary: CalleeSummary = .{
            .param_offsets = param_offsets,
            .param_reaches_whole = param_reaches_whole,
            .any_whole_alloc = false,
        };

        var scratch_arena = collections.SingleThreadArena.init(allocator);
        defer scratch_arena.deinit();
        const scratch = scratch_arena.allocator();

        var search = try Search.init(store, &summary, scratch);
        try search.run();

        return summary;
    }

    pub fn deinit(self: *CalleeSummary, allocator: Allocator) void {
        if (self.param_offsets.len != 0) allocator.free(self.param_offsets);
        self.param_reaches_whole.deinit(allocator);
        self.* = .empty;
    }

    pub fn paramReachesWholeAlloc(self: *const CalleeSummary, proc_id: LirProcSpecId, param_idx: usize) bool {
        const idx = @backingInt(proc_id);
        if (idx + 1 >= self.param_offsets.len) {
            invariant("owned_query_gate callee proc {d} out of bounds for CalleeSummary (len {d})", .{ idx, self.param_offsets.len });
        }
        const start = self.param_offsets[idx];
        const end = self.param_offsets[idx + 1];
        if (param_idx >= end - start) {
            invariant("owned_query_gate call arg {d} exceeds callee proc {d} param count {d}", .{ param_idx, idx, end - start });
        }
        return self.param_reaches_whole.isSet(start + param_idx);
    }

    const Search = struct {
        const unvisited = std.math.maxInt(u32);

        const Range = struct {
            start: u32,
            end: u32,
        };

        const Frame = struct {
            proc: u32,
            next_call: u32,
        };

        store: *const LirStore,
        summary: *CalleeSummary,
        scratch: Allocator,
        order: []u32,
        low: []u32,
        on_stack: std.bit_set.DynamicBitSetUnmanaged,
        in_component: std.bit_set.DynamicBitSetUnmanaged,
        has_local_whole_alloc: std.bit_set.DynamicBitSetUnmanaged,
        any_param_reaches: std.bit_set.DynamicBitSetUnmanaged,
        call_ranges: []Range,
        calls: std.ArrayList(u32) = .empty,
        component_stack: std.ArrayList(u32) = .empty,
        path: std.ArrayList(Frame) = .empty,
        next_order: u32 = 0,

        fn init(store: *const LirStore, summary: *CalleeSummary, scratch: Allocator) Allocator.Error!Search {
            const proc_count = store.procSpecCount();
            const order = try scratch.alloc(u32, proc_count);
            @memset(order, unvisited);
            return .{
                .store = store,
                .summary = summary,
                .scratch = scratch,
                .order = order,
                .low = try scratch.alloc(u32, proc_count),
                .on_stack = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(scratch, proc_count),
                .in_component = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(scratch, proc_count),
                .has_local_whole_alloc = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(scratch, proc_count),
                .any_param_reaches = try std.bit_set.DynamicBitSetUnmanaged.initEmpty(scratch, proc_count),
                .call_ranges = try scratch.alloc(Range, proc_count),
            };
        }

        fn run(self: *Search) Allocator.Error!void {
            for (0..self.order.len) |root| {
                if (self.order[root] != unvisited) continue;
                try self.visit(@intCast(root));
                while (self.path.items.len > 0) {
                    const frame = &self.path.items[self.path.items.len - 1];
                    const proc = frame.proc;
                    if (frame.next_call < self.call_ranges[proc].end) {
                        const callee = self.calls.items[frame.next_call];
                        frame.next_call += 1;
                        if (self.order[callee] == unvisited) {
                            try self.visit(callee);
                        } else if (self.on_stack.isSet(callee)) {
                            self.low[proc] = @min(self.low[proc], self.order[callee]);
                        }
                        continue;
                    }
                    _ = self.path.pop();
                    if (self.path.items.len > 0) {
                        const caller = self.path.items[self.path.items.len - 1].proc;
                        self.low[caller] = @min(self.low[caller], self.low[proc]);
                    }
                    if (self.low[proc] == self.order[proc]) try self.solveComponent(proc);
                }
            }
        }

        fn visit(self: *Search, proc: u32) Allocator.Error!void {
            self.order[proc] = self.next_order;
            self.low[proc] = self.next_order;
            self.next_order += 1;
            self.on_stack.set(proc);
            try self.component_stack.append(self.scratch, proc);

            const call_start: u32 = @intCast(self.calls.items.len);
            const proc_id: LirProcSpecId = @fromBackingInt(proc);
            if (self.store.getProcSpecImmediate(proc_id).arcBody()) |body| {
                var visited = collections.DenseMap(CFStmtId, void).init(self.scratch);
                defer visited.deinit();
                var work = std.ArrayList(CFStmtId).empty;
                defer work.deinit(self.scratch);
                try work.append(self.scratch, body);
                while (work.pop()) |stmt_id| {
                    if ((try visited.getOrPut(stmt_id)).found_existing) continue;
                    const stmt = self.store.getCFStmt(stmt_id);
                    switch (stmt) {
                        .assign_call => |assign| {
                            const callee = @backingInt(assign.proc);
                            if (callee >= self.order.len) {
                                invariant("owned_query_gate assign_call targets proc {d} outside LirStore (count {d})", .{ callee, self.order.len });
                            }
                            try self.calls.append(self.scratch, callee);
                        },
                        .assign_low_level => |assign| {
                            const arg_count = GuardedList.borrowLen(self.store.getLocalSpan(assign.args));
                            if (arg_count > 0 and assign.op.listOwnershipAssumption() == .whole_allocation) {
                                self.has_local_whole_alloc.set(proc);
                                self.summary.any_whole_alloc = true;
                            }
                        },
                        .init_uninitialized,
                        .assign_literal,
                        .assign_ref,
                        .assign_call_erased,
                        .assign_packed_erased_fn,
                        .assign_list,
                        .assign_struct,
                        .assign_tag,
                        .store_struct,
                        .store_tag,
                        .set_local,
                        .dyn,
                        .join,
                        .jump,
                        .ret,
                        .switch_stmt,
                        .switch_initialized_payload,
                        .str_match,
                        .str_match_set,
                        .debug,
                        .expect,
                        .expect_err,
                        .runtime_error,
                        .comptime_exhaustiveness_failed,
                        .incref,
                        .decref,
                        .decref_if_initialized,
                        .free,
                        .crash,
                        => {},
                    }
                    try body_clone.appendSuccessors(self.store, &work, stmt_id, self.scratch);
                }
            }
            self.call_ranges[proc] = .{ .start = call_start, .end = @intCast(self.calls.items.len) };
            try self.path.append(self.scratch, .{ .proc = proc, .next_call = call_start });
        }

        fn solveComponent(self: *Search, root: u32) Allocator.Error!void {
            var first = self.component_stack.items.len;
            while (true) {
                first -= 1;
                self.on_stack.unset(self.component_stack.items[first]);
                if (self.component_stack.items[first] == root) break;
            }
            const members = self.component_stack.items[first..];
            defer self.component_stack.shrinkRetainingCapacity(first);

            // Fast skip: if no member has a local `whole_allocation` op and no
            // outgoing callee in a lower SCC reaches one through any parameter,
            // no parameter of any member can reach one.
            var needs_solve = false;
            for (members) |member| {
                if (self.has_local_whole_alloc.isSet(member)) {
                    needs_solve = true;
                    break;
                }
                const cr = self.call_ranges[member];
                for (self.calls.items[cr.start..cr.end]) |callee| {
                    if (self.any_param_reaches.isSet(callee)) {
                        needs_solve = true;
                        break;
                    }
                }
                if (needs_solve) break;
            }
            if (!needs_solve) return;

            for (members) |member| self.in_component.set(member);
            defer for (members) |member| self.in_component.unset(member);

            const MemberData = struct {
                proc: LirProcSpecId,
                uf: ProcUnionFind,
                param_nodes: []u32,
                call_sites: std.ArrayList(CallSite),
            };
            const members_data = try self.scratch.alloc(MemberData, members.len);
            for (members, members_data) |member, *data| {
                const proc_id: LirProcSpecId = @fromBackingInt(member);
                const spec = self.store.getProcSpecImmediate(proc_id);
                const args = self.store.getLocalSpan(spec.args);
                const arg_count = GuardedList.borrowLen(args);
                data.* = .{
                    .proc = proc_id,
                    .uf = ProcUnionFind.init(self.scratch),
                    .param_nodes = try self.scratch.alloc(u32, arg_count),
                    .call_sites = .empty,
                };
                if (spec.arcBody()) |body| {
                    var call_ctx: CallSiteCollector = .{
                        .in_component = &self.in_component,
                        .call_sites = &data.call_sites,
                        .scratch = self.scratch,
                    };
                    try data.uf.collectBody(self.store, body, self.summary, &call_ctx);
                }
                for (0..arg_count) |i| {
                    data.param_nodes[i] = try data.uf.ensureNode(GuardedList.at(args, i));
                }
            }

            var changed = true;
            while (changed) {
                changed = false;
                for (members_data) |*m| {
                    for (m.call_sites.items) |cs| {
                        for (cs.arg_nodes, 0..) |arg_node, arg_idx| {
                            if (self.summary.paramReachesWholeAlloc(cs.callee, arg_idx)) {
                                m.uf.markWholeAllocNode(arg_node);
                            }
                        }
                    }
                    const proc_idx = @backingInt(m.proc);
                    for (m.param_nodes, 0..) |param_node, param_idx| {
                        if (!self.summary.paramReachesWholeAlloc(m.proc, param_idx) and m.uf.isWholeAllocNode(param_node)) {
                            const bit = self.summary.param_offsets[proc_idx] + @as(u32, @intCast(param_idx));
                            self.summary.param_reaches_whole.set(bit);
                            self.any_param_reaches.set(proc_idx);
                            changed = true;
                        }
                    }
                }
            }
        }
    };
};

/// Precomputed per-procedure gate answering whether `list_owned_unique` on any
/// local in that procedure may be answered from a proof (`needsOnlyWindow`).
pub const ProcGate = struct {
    /// Locals whose equivalence class reaches a `whole_allocation` op, sorted
    /// by `@backingInt` for O(log K) lookup. Empty when no local reaches one.
    bad_locals: []const LocalId = &.{},

    pub const empty: ProcGate = .{};

    pub fn init(
        result_allocator: Allocator,
        scratch_allocator: Allocator,
        store: *const LirStore,
        body: CFStmtId,
        callee_summary: ?*const CalleeSummary,
    ) Allocator.Error!ProcGate {
        if (callee_summary) |summary| {
            if (!summary.any_whole_alloc) return .empty;
        }
        var uf = ProcUnionFind.init(scratch_allocator);
        defer uf.deinit();
        try uf.collectBody(store, body, callee_summary, null);
        if (!uf.any_whole_alloc) return .empty;

        var bad = std.ArrayList(LocalId).empty;
        defer bad.deinit(scratch_allocator);
        var it = uf.local_to_node.iterator();
        while (it.next()) |entry| {
            if (uf.isWholeAllocNode(entry.value_ptr.*)) {
                try bad.append(scratch_allocator, entry.key_ptr.*);
            }
        }
        if (bad.items.len == 0) return .empty;
        std.mem.sort(LocalId, bad.items, {}, struct {
            fn lessThan(_: void, a: LocalId, b: LocalId) bool {
                return @backingInt(a) < @backingInt(b);
            }
        }.lessThan);
        return .{ .bad_locals = try result_allocator.dupe(LocalId, bad.items) };
    }

    pub fn deinit(self: *ProcGate, allocator: Allocator) void {
        if (self.bad_locals.len != 0) allocator.free(self.bad_locals);
        self.* = .empty;
    }

    /// Whether a `list_owned_unique` query of `list` may be answered one from
    /// a proof that `list` is the only reference to the items in its window.
    pub fn needsOnlyWindow(self: *const ProcGate, list: LocalId) bool {
        if (self.bad_locals.len == 0) return true;
        return std.sort.binarySearch(LocalId, self.bad_locals, list, struct {
            fn order(key: LocalId, item: LocalId) std.math.Order {
                return std.math.order(@backingInt(key), @backingInt(item));
            }
        }.order) == null;
    }
};

const CallSite = struct {
    callee: LirProcSpecId,
    arg_nodes: []u32,
};

const CallSiteCollector = struct {
    in_component: *const std.bit_set.DynamicBitSetUnmanaged,
    call_sites: *std.ArrayList(CallSite),
    scratch: Allocator,
};

/// Compact union-find over only the `LocalId`s touched inside one procedure,
/// keeping memory proportional to the procedure rather than `store.localCount()`.
const ProcUnionFind = struct {
    const Node = struct {
        parent: u32,
        rank: u8 = 0,
        whole_alloc: bool = false,
    };

    allocator: Allocator,
    local_to_node: collections.DenseMap(LocalId, u32),
    nodes: std.ArrayList(Node) = .empty,
    any_whole_alloc: bool = false,
    reads: std.ArrayList(LocalId) = .empty,
    defs: std.ArrayList(LocalId) = .empty,

    fn init(allocator: Allocator) ProcUnionFind {
        return .{
            .allocator = allocator,
            .local_to_node = collections.DenseMap(LocalId, u32).init(allocator),
        };
    }

    fn deinit(self: *ProcUnionFind) void {
        self.local_to_node.deinit();
        self.nodes.deinit(self.allocator);
        self.reads.deinit(self.allocator);
        self.defs.deinit(self.allocator);
    }

    fn ensureNode(self: *ProcUnionFind, local: LocalId) Allocator.Error!u32 {
        const gop = try self.local_to_node.getOrPut(local);
        if (!gop.found_existing) {
            const id: u32 = @intCast(self.nodes.items.len);
            try self.nodes.append(self.allocator, .{ .parent = id });
            gop.value_ptr.* = id;
        }
        return gop.value_ptr.*;
    }

    fn find(self: *ProcUnionFind, idx: u32) u32 {
        var root = idx;
        while (self.nodes.items[root].parent != root) {
            root = self.nodes.items[root].parent;
        }
        var cur = idx;
        while (cur != root) {
            const next = self.nodes.items[cur].parent;
            self.nodes.items[cur].parent = root;
            cur = next;
        }
        return root;
    }

    fn uniteNodes(self: *ProcUnionFind, a: u32, b: u32) u32 {
        var ra = self.find(a);
        var rb = self.find(b);
        if (ra == rb) return ra;
        if (self.nodes.items[ra].rank < self.nodes.items[rb].rank) {
            std.mem.swap(u32, &ra, &rb);
        }
        self.nodes.items[rb].parent = ra;
        if (self.nodes.items[ra].rank == self.nodes.items[rb].rank) {
            self.nodes.items[ra].rank += 1;
        }
        self.nodes.items[ra].whole_alloc = self.nodes.items[ra].whole_alloc or self.nodes.items[rb].whole_alloc;
        return ra;
    }

    fn uniteLocals(self: *ProcUnionFind, a: LocalId, b: LocalId) Allocator.Error!void {
        if (a == b) return;
        const na = try self.ensureNode(a);
        const nb = try self.ensureNode(b);
        _ = self.uniteNodes(na, nb);
    }

    fn markWholeAllocNode(self: *ProcUnionFind, idx: u32) void {
        const root = self.find(idx);
        self.nodes.items[root].whole_alloc = true;
        self.any_whole_alloc = true;
    }

    fn markWholeAllocLocal(self: *ProcUnionFind, local: LocalId) Allocator.Error!void {
        const node = try self.ensureNode(local);
        self.markWholeAllocNode(node);
    }

    fn isWholeAllocNode(self: *ProcUnionFind, idx: u32) bool {
        return self.nodes.items[self.find(idx)].whole_alloc;
    }

    fn collectBody(
        self: *ProcUnionFind,
        store: *const LirStore,
        body: CFStmtId,
        callee_summary: ?*const CalleeSummary,
        call_collector: ?*CallSiteCollector,
    ) Allocator.Error!void {
        var visited = collections.DenseMap(CFStmtId, void).init(self.allocator);
        defer visited.deinit();
        var work = std.ArrayList(CFStmtId).empty;
        defer work.deinit(self.allocator);
        try work.append(self.allocator, body);
        while (work.pop()) |stmt_id| {
            // Statement graphs share tails, so a statement can be reached twice.
            if ((try visited.getOrPut(stmt_id)).found_existing) continue;
            try self.noteStmt(store, store.getCFStmt(stmt_id), callee_summary, call_collector);
            try body_clone.appendSuccessors(store, &work, stmt_id, self.allocator);
        }
    }

    /// Every local a statement reads flows into every local it defines or
    /// writes through, in O(R + D) via a single anchor node.
    fn addReadsIntoDefs(self: *ProcUnionFind, store: *const LirStore, stmt: LIR.CFStmt) Allocator.Error!void {
        const reads = &self.reads;
        const defs = &self.defs;
        reads.clearRetainingCapacity();
        defs.clearRetainingCapacity();
        const Collect = struct {
            list: *std.ArrayList(LocalId),
            allocator: Allocator,
            fn note(ctx: @This(), local: LocalId) Allocator.Error!void {
                try ctx.list.append(ctx.allocator, local);
            }
        };
        try body_clone.tryForEachStmtRead(store, stmt, Collect{ .list = reads, .allocator = self.allocator }, Collect.note);
        try body_clone.tryForEachStmtDef(store, stmt, Collect{ .list = defs, .allocator = self.allocator }, Collect.note);
        if (body_clone.writtenLocal(stmt)) |written| try defs.append(self.allocator, written);
        if (reads.items.len == 0 or defs.items.len == 0) return;
        var anchor = try self.ensureNode(reads.items[0]);
        for (reads.items[1..]) |read| {
            anchor = self.uniteNodes(anchor, try self.ensureNode(read));
        }
        for (defs.items) |def| {
            anchor = self.uniteNodes(anchor, try self.ensureNode(def));
        }
    }

    fn noteDyn(self: *ProcUnionFind, store: *const LirStore, dyn_stmt: anytype) Allocator.Error!void {
        const target = dyn_stmt.target orelse return;
        switch (store.stmtRow(dyn_stmt.data)) {
            .frame_alloc,
            .frame_region,
            .place,
            .address,
            .erased_slot,
            .table_entry,
            .tag_discriminant,
            .slot_alloc,
            .eq,
            .hash,
            .inspect,
            => {},
            .copy => |op| try self.uniteLocals(op.src, target),
            .field_addr => |op| try self.uniteLocals(op.base, target),
            .list_item_addr => |op| try self.uniteLocals(op.list, target),
            .box_payload_addr => |op| try self.uniteLocals(op.box, target),
            .tag_payload_addr => |op| try self.uniteLocals(op.base, target),
            .record => |op| {
                const fields = store.getLocalSpan(op.fields);
                for (0..GuardedList.borrowLen(fields)) |i| try self.uniteLocals(GuardedList.at(fields, i), target);
            },
            .record_update => |op| {
                try self.uniteLocals(op.base, target);
                const values = store.getLocalSpan(op.values);
                for (0..GuardedList.borrowLen(values)) |i| try self.uniteLocals(GuardedList.at(values, i), target);
            },
            .tag => |op| {
                const payloads = store.getLocalSpan(op.payloads);
                for (0..GuardedList.borrowLen(payloads)) |i| try self.uniteLocals(GuardedList.at(payloads, i), target);
            },
            .list => |op| {
                const elems = store.getLocalSpan(op.elems);
                for (0..GuardedList.borrowLen(elems)) |i| try self.uniteLocals(GuardedList.at(elems, i), target);
            },
            .box => |op| try self.uniteLocals(op.payload, target),
            .slot_store => |op| {
                try self.uniteLocals(op.slot, target);
                try self.uniteLocals(op.value, target);
            },
            .call_erased => |op| {
                try self.uniteLocals(op.closure, target);
                if (op.args) |args| try self.uniteLocals(args, target);
                if (op.reuse_source.get()) |reuse| try self.uniteLocals(reuse, target);
            },
            .closure => |op| {
                try self.uniteLocals(op.capture, target);
                if (op.reuse) |reuse| try self.uniteLocals(reuse, target);
            },
            .view => |op| {
                try self.uniteLocals(op.address, target);
                if (op.owner) |owner| try self.uniteLocals(owner, target);
            },
            .adapt => |op| try self.uniteLocals(op.src, target),
        }
    }

    fn noteStmt(
        self: *ProcUnionFind,
        store: *const LirStore,
        stmt: LIR.CFStmt,
        callee_summary: ?*const CalleeSummary,
        call_collector: ?*CallSiteCollector,
    ) Allocator.Error!void {
        switch (stmt) {
            .assign_ref => |assign| switch (assign.op.kind) {
                // A reference to the list, or to a value inside a container
                // that may hold it.
                .local, .field, .tag_payload, .tag_payload_struct, .list_reinterpret, .nominal => try self.uniteLocals(assign.op.source, assign.target),
                // A discriminant is a number.
                .discriminant => {},
            },
            .assign_low_level => |assign| {
                const args = store.getLocalSpan(assign.args);
                const arg_count = GuardedList.borrowLen(args);
                if (arg_count > 0) switch (assign.op.listOwnershipAssumption()) {
                    .whole_allocation => try self.markWholeAllocLocal(GuardedList.at(args, 0)),
                    .none, .window, .spare_capacity, .retypable_allocation => {},
                };
                const effect = store.stmtRow(assign.rc_effect);
                const all_args: u64 = std.math.maxInt(u64);
                const effect_held: u64 = if (effect.retain_result and effect.result_borrows_args == 0)
                    all_args
                else
                    effect.consume_args | effect.result_aliases_consumed_args | effect.result_shares_args |
                        effect.result_borrows_args | effect.retain_args;
                const held = assign.op.resultMayHoldArgMask() | effect_held;
                for (0..@min(arg_count, 64)) |i| {
                    if ((held & (@as(u64, 1) << @intCast(i))) == 0) continue;
                    try self.uniteLocals(GuardedList.at(args, i), assign.target);
                }
                if (effect.args_stored_into != 0) {
                    const stored_raw = effect.consume_args | effect.retain_args;
                    const stored = if (stored_raw != 0) stored_raw else ~effect.args_stored_into;
                    for (0..@min(arg_count, 64)) |dst| {
                        if ((effect.args_stored_into & (@as(u64, 1) << @intCast(dst))) == 0) continue;
                        const dst_local = GuardedList.at(args, dst);
                        for (0..@min(arg_count, 64)) |src| {
                            if ((stored & (@as(u64, 1) << @intCast(src))) == 0) continue;
                            try self.uniteLocals(GuardedList.at(args, src), dst_local);
                        }
                    }
                }
            },
            .assign_call => |assign| {
                const args = store.getLocalSpan(assign.args);
                const arg_count = GuardedList.borrowLen(args);
                for (0..arg_count) |i| {
                    const arg = GuardedList.at(args, i);
                    try self.uniteLocals(arg, assign.target);
                    if (callee_summary) |summary| {
                        if (summary.paramReachesWholeAlloc(assign.proc, i)) {
                            try self.markWholeAllocLocal(arg);
                        }
                    }
                }
                if (call_collector) |collector| {
                    if (collector.in_component.isSet(@backingInt(assign.proc))) {
                        const arg_nodes = try collector.scratch.alloc(u32, arg_count);
                        for (0..arg_count) |i| {
                            arg_nodes[i] = try self.ensureNode(GuardedList.at(args, i));
                        }
                        try collector.call_sites.append(collector.scratch, .{
                            .callee = assign.proc,
                            .arg_nodes = arg_nodes,
                        });
                    }
                }
            },
            .dyn => |dyn_stmt| try self.noteDyn(store, dyn_stmt),
            // A callee may return what it was given, and a container or a
            // write holds what it was built from.
            .assign_call_erased,
            .assign_packed_erased_fn,
            .assign_list,
            .assign_struct,
            .assign_tag,
            .store_struct,
            .store_tag,
            .set_local,
            .str_match,
            .str_match_set,
            => try self.addReadsIntoDefs(store, stmt),
            // These hold nothing new: they bind no local, or bind one from
            // no local.
            .init_uninitialized,
            .assign_literal,
            .join,
            .jump,
            .ret,
            .switch_stmt,
            .switch_initialized_payload,
            .debug,
            .expect,
            .expect_err,
            .runtime_error,
            .comptime_exhaustiveness_failed,
            .incref,
            .decref,
            .decref_if_initialized,
            .free,
            .crash,
            => {},
        }
    }
};

/// Whether a `list_owned_unique` query of `list` in the procedure whose body
/// is `body` may be answered one from a proof that `list` is the only
/// reference to the items in its window: no local that may hold `list`
/// reaches an operation that assumes a whole allocation.
pub fn answerNeedsOnlyWindow(store: *const LirStore, body: CFStmtId, list: LocalId, allocator: Allocator) Allocator.Error!bool {
    var summary: ?CalleeSummary = if (store.procSpecCount() > 0)
        try CalleeSummary.init(store, allocator)
    else
        null;
    defer if (summary) |*s| s.deinit(allocator);
    // If `body` is standalone (not registered as a proc spec) while other
    // proc specs exist, avoid skipping `body` when `summary.any_whole_alloc` is false.
    const gate_summary: ?*const CalleeSummary = if (summary) |*s|
        (if (s.any_whole_alloc) s else null)
    else
        null;
    var gate = try ProcGate.init(allocator, allocator, store, body, gate_summary);
    defer gate.deinit(allocator);
    return gate.needsOnlyWindow(list);
}

test "gate refuses list stored via ptr_store and loaded via ptr_load before list_set_len_unsafe" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const p = try store.addLocal(.{ .layout_idx = .u64 });
    const done = try store.addLocal(.{ .layout_idx = .zst });
    const x = try store.addLocal(.{ .layout_idx = .u64 });
    const len = try store.addLocal(.{ .layout_idx = .u64 });
    const cut = try store.addLocal(.{ .layout_idx = .u64 });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = cut } }, .test_fixture);
    const set_len = try store.addLowLevelStmt(cut, .list_set_len_unsafe, &.{ x, len }, ret, .test_fixture);
    const load = try store.addLowLevelStmt(x, .ptr_load, &.{p}, set_len, .test_fixture);
    const write = try store.addLowLevelStmt(done, .ptr_store, &.{ p, list }, load, .test_fixture);
    const alloca = try store.addLowLevelStmt(p, .ptr_alloca, &.{}, write, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = alloca } }, .test_fixture);

    try testing.expect(!try answerNeedsOnlyWindow(&store, body, list, testing.allocator));
}

test "gate refuses list moved into outer list via list_map_write_unsafe and extracted via list_move_out_unsafe" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const outer0 = try store.addLocal(.{ .layout_idx = .u64 });
    const outer1 = try store.addLocal(.{ .layout_idx = .u64 });
    const idx = try store.addLocal(.{ .layout_idx = .u64 });
    const m = try store.addLocal(.{ .layout_idx = .u64 });
    const cut = try store.addLocal(.{ .layout_idx = .u64 });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = cut } }, .test_fixture);
    const set_len = try store.addLowLevelStmt(cut, .list_set_len_unsafe, &.{ m, idx }, ret, .test_fixture);
    const move_out = try store.addLowLevelStmt(m, .list_move_out_unsafe, &.{ outer1, idx }, set_len, .test_fixture);
    const write = try store.addLowLevelStmt(outer1, .list_map_write_unsafe, &.{ outer0, idx, list }, move_out, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = write } }, .test_fixture);

    try testing.expect(!try answerNeedsOnlyWindow(&store, body, list, testing.allocator));
}

test "gate does not alias unrelated lists through shared dynamic descriptors" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const other = try store.addLocal(.{ .layout_idx = .u64 });
    const desc = try store.addLocal(.{ .layout_idx = .u64 });
    const idx = try store.addLocal(.{ .layout_idx = .u64 });
    const item_a = try store.addLocal(.{ .layout_idx = .u64 });
    const item_b = try store.addLocal(.{ .layout_idx = .u64 });
    const cut = try store.addLocal(.{ .layout_idx = .u64 });

    const ret = try store.addCFStmt(.{ .ret = .{ .value = cut } }, .test_fixture);
    const set_len = try store.addLowLevelStmt(cut, .list_set_len_unsafe, &.{ other, idx }, ret, .test_fixture);
    const dyn_b = try store.addDynStmt(item_b, .{ .list_item_addr = .{ .list = other, .elem_desc = desc, .index = idx } }, set_len, .test_fixture);
    const dyn_a = try store.addDynStmt(item_a, .{ .list_item_addr = .{ .list = list, .elem_desc = desc, .index = idx } }, dyn_b, .test_fixture);
    const body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = dyn_a } }, .test_fixture);

    try testing.expect(try answerNeedsOnlyWindow(&store, body, list, testing.allocator));
}

test "gate refuses list passed directly to callee that runs list_set_len_unsafe on parameter" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    const c_param = try store.addLocal(.{ .layout_idx = .u64 });
    const c_len = try store.addLocal(.{ .layout_idx = .u64 });
    const c_cut = try store.addLocal(.{ .layout_idx = .u64 });
    const c_ret = try store.addCFStmt(.{ .ret = .{ .value = c_cut } }, .test_fixture);
    const c_set_len = try store.addLowLevelStmt(c_cut, .list_set_len_unsafe, &.{ c_param, c_len }, c_ret, .test_fixture);
    const c_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_len,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = c_set_len,
    } }, .test_fixture);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(1),
        .args = try store.addLocalSpan(&.{c_param}),
        .body = .some(c_lit),
        .ret_layout = .u64,
    }, .none);

    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const res = try store.addLocal(.{ .layout_idx = .u64 });
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = res } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = res,
        .proc = callee,
        .args = try store.addLocalSpan(&.{list}),
        .next = caller_ret,
    } }, .test_fixture);
    const caller_body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = call } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(2),
        .args = LIR.LocalSpan.empty(),
        .body = .some(caller_body),
        .ret_layout = .u64,
    }, .none);

    try testing.expect(!try answerNeedsOnlyWindow(&store, caller_body, list, testing.allocator));
}

test "gate refuses list wrapped in struct and cut by callee field extraction" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    // Models Dict.update -> dict_remove_vacated_bucket_data: callee takes a
    // struct parameter, extracts field 0, and runs list_set_len_unsafe on it.
    const c_struct = try store.addLocal(.{ .layout_idx = .u64 });
    const c_field = try store.addLocal(.{ .layout_idx = .u64 });
    const c_len = try store.addLocal(.{ .layout_idx = .u64 });
    const c_cut = try store.addLocal(.{ .layout_idx = .u64 });
    const c_ret = try store.addCFStmt(.{ .ret = .{ .value = c_cut } }, .test_fixture);
    const c_set_len = try store.addLowLevelStmt(c_cut, .list_set_len_unsafe, &.{ c_field, c_len }, c_ret, .test_fixture);
    const c_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_len,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = c_set_len,
    } }, .test_fixture);
    const c_extract = try store.addCFStmt(.{ .assign_ref = .{
        .target = c_field,
        .op = LIR.RefOp.field(c_struct, 0),
        .next = c_lit,
    } }, .test_fixture);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(3),
        .args = try store.addLocalSpan(&.{c_struct}),
        .body = .some(c_extract),
        .ret_layout = .u64,
    }, .none);

    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const boxed = try store.addLocal(.{ .layout_idx = .u64 });
    const res = try store.addLocal(.{ .layout_idx = .u64 });
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = res } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = res,
        .proc = callee,
        .args = try store.addLocalSpan(&.{boxed}),
        .next = caller_ret,
    } }, .test_fixture);
    const pack = try store.addCFStmt(.{ .assign_struct = .{
        .target = boxed,
        .fields = try store.addLocalSpan(&.{list}),
        .next = call,
    } }, .test_fixture);
    const caller_body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = pack } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(4),
        .args = LIR.LocalSpan.empty(),
        .body = .some(caller_body),
        .ret_layout = .u64,
    }, .none);

    try testing.expect(!try answerNeedsOnlyWindow(&store, caller_body, list, testing.allocator));
}

test "gate admits list passed to callee that only uses window ops" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    // Models sort_impl -> sort_direct: callee only moves/writes slots in window.
    const c_param = try store.addLocal(.{ .layout_idx = .u64 });
    const c_idx = try store.addLocal(.{ .layout_idx = .u64 });
    const c_item = try store.addLocal(.{ .layout_idx = .u64 });
    const c_out = try store.addLocal(.{ .layout_idx = .u64 });
    const c_ret = try store.addCFStmt(.{ .ret = .{ .value = c_out } }, .test_fixture);
    const c_write = try store.addLowLevelStmt(c_out, .list_map_write_unsafe, &.{ c_param, c_idx, c_item }, c_ret, .test_fixture);
    const c_move = try store.addLowLevelStmt(c_item, .list_move_out_unsafe, &.{ c_param, c_idx }, c_write, .test_fixture);
    const c_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = c_idx,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = c_move,
    } }, .test_fixture);
    const callee = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(5),
        .args = try store.addLocalSpan(&.{c_param}),
        .body = .some(c_lit),
        .ret_layout = .u64,
    }, .none);

    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const res = try store.addLocal(.{ .layout_idx = .u64 });
    const caller_ret = try store.addCFStmt(.{ .ret = .{ .value = res } }, .test_fixture);
    const call = try store.addCFStmt(.{ .assign_call = .{
        .target = res,
        .proc = callee,
        .args = try store.addLocalSpan(&.{list}),
        .next = caller_ret,
    } }, .test_fixture);
    const caller_body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = call } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(6),
        .args = LIR.LocalSpan.empty(),
        .body = .some(caller_body),
        .ret_layout = .u64,
    }, .none);

    try testing.expect(try answerNeedsOnlyWindow(&store, caller_body, list, testing.allocator));
}

test "gate propagates whole-allocation assumption across mutually recursive SCC" {
    const testing = std.testing;
    var store = LirStore.init(testing.allocator);
    defer store.deinit();

    // Pre-reserve proc A and proc B so each can call the other.
    const a_param = try store.addLocal(.{ .layout_idx = .u64 });
    const a_flag = try store.addLocal(.{ .layout_idx = .u64 });
    const a_res = try store.addLocal(.{ .layout_idx = .u64 });
    const proc_a = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(7),
        .args = try store.addLocalSpan(&.{a_param}),
        .body = .none,
        .ret_layout = .u64,
    }, .none);

    const b_param = try store.addLocal(.{ .layout_idx = .u64 });
    const b_flag = try store.addLocal(.{ .layout_idx = .u64 });
    const b_len = try store.addLocal(.{ .layout_idx = .u64 });
    const b_cut = try store.addLocal(.{ .layout_idx = .u64 });
    const b_call_res = try store.addLocal(.{ .layout_idx = .u64 });
    const b_ret = try store.addCFStmt(.{ .ret = .{ .value = b_cut } }, .test_fixture);
    const b_set_len = try store.addLowLevelStmt(b_cut, .list_set_len_unsafe, &.{ b_param, b_len }, b_ret, .test_fixture);
    const b_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = b_len,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = b_set_len,
    } }, .test_fixture);
    const b_call_a = try store.addCFStmt(.{ .assign_call = .{
        .target = b_call_res,
        .proc = proc_a,
        .args = try store.addLocalSpan(&.{b_param}),
        .next = b_lit,
    } }, .test_fixture);
    const b_switch = try store.addCFStmt(.{ .switch_stmt = .{
        .cond = b_flag,
        .branches = try store.addCFSwitchBranches(&.{.{ .value = 1, .body = b_call_a }}),
        .default_branch = b_lit,
    } }, .test_fixture);
    const proc_b = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(8),
        .args = try store.addLocalSpan(&.{ b_param, b_flag }),
        .body = .some(b_switch),
        .ret_layout = .u64,
    }, .none);

    const a_ret = try store.addCFStmt(.{ .ret = .{ .value = a_res } }, .test_fixture);
    const a_call_b = try store.addCFStmt(.{ .assign_call = .{
        .target = a_res,
        .proc = proc_b,
        .args = try store.addLocalSpan(&.{ a_param, a_flag }),
        .next = a_ret,
    } }, .test_fixture);
    const a_flag_lit = try store.addCFStmt(.{ .assign_literal = .{
        .target = a_flag,
        .value = .{ .i64_literal = .{ .value = 0, .layout_idx = .u64 } },
        .next = a_call_b,
    } }, .test_fixture);
    store.getProcSpecPtr(proc_a).body = .some(a_flag_lit);

    // Caller creates `list` and calls `proc_a(list)`.
    const list = try store.addLocal(.{ .layout_idx = .u64 });
    const c_res = try store.addLocal(.{ .layout_idx = .u64 });
    const c_ret = try store.addCFStmt(.{ .ret = .{ .value = c_res } }, .test_fixture);
    const c_call = try store.addCFStmt(.{ .assign_call = .{
        .target = c_res,
        .proc = proc_a,
        .args = try store.addLocalSpan(&.{list}),
        .next = c_ret,
    } }, .test_fixture);
    const c_body = try store.addCFStmt(.{ .assign_list = .{ .target = list, .elems = LIR.LocalSpan.empty(), .next = c_call } }, .test_fixture);
    _ = try store.addProcSpec(.{
        .name = store.freshSyntheticSymbol(),
        .identity = LIR.ProcIdentity.forTest(9),
        .args = LIR.LocalSpan.empty(),
        .body = .some(c_body),
        .ret_layout = .u64,
    }, .none);

    var summary = try CalleeSummary.init(&store, testing.allocator);
    defer summary.deinit(testing.allocator);
    try testing.expect(summary.paramReachesWholeAlloc(proc_b, 0));
    try testing.expect(!summary.paramReachesWholeAlloc(proc_b, 1));
    try testing.expect(summary.paramReachesWholeAlloc(proc_a, 0));
    try testing.expect(!try answerNeedsOnlyWindow(&store, c_body, list, testing.allocator));
}
