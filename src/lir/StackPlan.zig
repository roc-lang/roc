//! Exact procedure-local stack lifetimes. Straight-line lifetimes are intervals;
//! only block boundaries participate in backward propagation. No per-statement
//! live sets or pairwise interference graph are materialized.
const std = @import("std");
const collections = @import("collections");
const LoopForest = collections.LoopForest;
const core = @import("lir_core");
const body_clone = @import("body_clone.zig");
const LIR = core.LIR;
const LirStore = core.LirStore;
const LocalId = LIR.LocalId;
const CFStmtId = LIR.CFStmtId;
const Allocator = std.mem.Allocator;
const OptionalU32 = collections.OptionalU32;
const Self = @This();

/// Debug-only count of membership probes into one value's lifetime: each
/// query of whether a position lies in its occupied ranges.
pub var lifetime_probes: @import("arc_state.zig").WorkCounter = .{};

allocator: Allocator,
/// Each local's index in `values`, by local id. Planning hands one map from
/// plan to plan (see `Indexes`).
local_indices: LocalIndices,
values: std.ArrayList(Value) = .empty,
nodes: std.ArrayList(Node) = .empty,
edges: std.ArrayList(Edge) = .empty,
accesses: std.ArrayList(Access) = .empty,
slots: std.ArrayList(Slot) = .empty,
/// Every value's live ranges, one contiguous run per value.
ranges: std.ArrayList(Range) = .empty,

// Solving's working storage, kept with the plan so a plan reused for the
// next procedure (see `Indexes`) allocates only past its earlier sizes.
blocks: std.ArrayList(Block) = .empty,
block_states: std.ArrayList(BlockState) = .empty,
loop_epochs: collections.EpochSet(u32, .stamps, .internal) = .{},
units: std.ArrayList(Unit) = .empty,
write_loops: std.ArrayList(u32) = .empty,
slot_order: std.ArrayList(u32) = .empty,
size_classes: std.ArrayList(SizeClass) = .empty,
/// Each slot size's class in `size_classes`. Sizes are structural keys, not
/// compiler identities.
class_of_size: std.AutoHashMapUnmanaged(u32, u32) = .empty,
reservations: std.ArrayList(Reservations) = .empty,
reservation_nodes: std.ArrayList(Reservations.Node) = .empty,
/// The block structure's storage, released after each solve with its
/// capacity kept.
structure_arena: collections.SingleThreadArena,

/// A local's index in a plan's `values`, by local id.
pub const LocalIndices = collections.DenseMap(LocalId, u32);

/// Indexes from store ids to a procedure's plan, which planning keeps empty
/// between procedures. A procedure's statement, join, and local ids can be
/// spread across their whole domains, so one set of indexes serves every
/// procedure a worker plans. The maps are paged, so each procedure costs only
/// the pages its own ids touch, never the whole id domain of the program.
pub const Indexes = struct {
    allocator: Allocator,
    /// The plan storage handed from procedure to procedure (see `takePlan`).
    plan: Self,
    /// Each planned statement's node, by statement id.
    node_of_stmt: collections.DenseMap(CFStmtId, u32),
    /// Each declared join's body.
    joins: collections.DenseMap(LIR.JoinPointId, CFStmtId),

    pub fn init(allocator: Allocator) Indexes {
        return .{
            .allocator = allocator,
            .plan = Self.init(allocator),
            .node_of_stmt = collections.DenseMap(CFStmtId, u32).init(allocator),
            .joins = collections.DenseMap(LIR.JoinPointId, CFStmtId).init(allocator),
        };
    }

    pub fn deinit(self: *Indexes) void {
        self.plan.deinit();
        self.node_of_stmt.deinit();
        self.joins.deinit();
    }

    /// An empty plan holding the storage of the procedures planned before.
    pub fn takePlan(self: *Indexes) Self {
        const plan = self.plan;
        self.plan = Self.init(self.allocator);
        return plan;
    }

    /// Empty `plan` and keep its storage for the next procedure.
    pub fn keepPlan(self: *Indexes, plan: *Self) void {
        plan.clearRetainingCapacity();
        self.plan.deinit();
        self.plan = plan.*;
        plan.* = Self.init(self.allocator);
    }

    /// The node planned for `stmt`.
    pub fn nodeOf(self: *const Indexes, stmt: CFStmtId) ?u32 {
        return self.node_of_stmt.get(stmt);
    }

    /// Record `stmt`'s node.
    pub fn setNode(self: *Indexes, stmt: CFStmtId, index: u32) Allocator.Error!void {
        try self.node_of_stmt.put(stmt, index);
    }

    /// Empty the statement nodes and the joins.
    pub fn clear(self: *Indexes) void {
        self.node_of_stmt.clearRetainingCapacity();
        self.joins.clearRetainingCapacity();
    }
};

/// How defining a value whose representative is another value touches the
/// representative's bytes.
pub const AliasDefinition = enum {
    /// It writes none of them: the alias names bytes the representative
    /// already holds, so its definition reads the representative.
    reads,
    /// It writes part of them first on every path that reaches the
    /// representative's other writes, so the bytes start living there.
    writes,
    /// It writes part of them after another definition began their life,
    /// so the bytes it leaves alone stay live across it.
    updates,
};

/// One local, or the representative of a proven immutable alias group.
pub const Value = struct {
    local: LocalId,
    representative: u32,
    /// How defining this value touches its representative's bytes, when it
    /// has a representative other than itself.
    alias_definition: AliasDefinition = .reads,
    definitions: u32 = 0,
    mutable: bool = false,
    size: u32 = 0,
    /// The value's physical slot, once placement assigns one.
    slot: OptionalU32 = .none,
    /// The value's run in `ranges`.
    range_start: u32 = 0,
    range_len: u32 = 0,

    /// The value's physical slot.
    pub fn slotIndex(self: Value) ?u32 {
        return self.slot.get();
    }
};
const Node = struct {
    /// The head of the node's successor edge chain.
    succ: OptionalU32 = .none,
    /// The head of the node's predecessor edge chain.
    pred: OptionalU32 = .none,
    succ_count: u32 = 0,
    pred_count: u32 = 0,
    /// The node's block, once lifetime solving lays out blocks.
    block: OptionalU32 = .none,
    /// The node's position; block layout writes it before any read.
    position: u32 = undefined,

    /// The node's block, which block layout has assigned.
    fn blockIndex(self: Node) u32 {
        return self.block.get().?;
    }
};
const Edge = struct { from: u32, to: u32, next_succ: OptionalU32, next_pred: OptionalU32 };
/// One explicit read and/or write of a value at a node.
pub const Access = struct { node: u32, value: u32, read: bool, write: bool };
const Block = struct { first: u32, start: u32, end: u32 };
/// A half-open span of solved positions.
pub const Range = struct { start: u32, end: u32 };
/// `epoch` is the value whose solving last wrote the state.
const BlockState = struct { epoch: OptionalU32 = .none, last_write: OptionalU32 = .none, propagated: bool = false };
/// A unit of propagation: a block, or a loop that writes the value nowhere
/// and so holds it at every position or at none.
const Unit = struct { loop: bool, index: u32 };
/// A physical slot's size.
pub const Slot = struct {
    size: u32,
};
/// A slot's disjoint occupied intervals, keyed by start.
const Reservations = std.Treap(Range, rangeOrder);
fn rangeOrder(a: Range, b: Range) std.math.Order {
    return std.math.order(a.start, b.start);
}

/// Start an empty procedure plan.
pub fn init(allocator: Allocator) Self {
    return .{
        .allocator = allocator,
        .local_indices = LocalIndices.init(allocator),
        .structure_arena = collections.SingleThreadArena.init(allocator),
    };
}
/// Release all storage.
pub fn deinit(self: *Self) void {
    const a = self.allocator;
    self.local_indices.deinit();
    self.values.deinit(a);
    self.nodes.deinit(a);
    self.edges.deinit(a);
    self.accesses.deinit(a);
    self.slots.deinit(a);
    self.ranges.deinit(a);
    self.blocks.deinit(a);
    self.block_states.deinit(a);
    self.loop_epochs.deinit(a);
    self.units.deinit(a);
    self.write_loops.deinit(a);
    self.slot_order.deinit(a);
    for (self.size_classes.items) |*class| class.deinit(a);
    self.size_classes.deinit(a);
    self.class_of_size.deinit(a);
    self.reservations.deinit(a);
    self.reservation_nodes.deinit(a);
    self.structure_arena.deinit();
}
/// Empty the plan for another procedure, keeping its storage.
pub fn clearRetainingCapacity(self: *Self) void {
    self.local_indices.clearRetainingCapacity();
    self.values.clearRetainingCapacity();
    self.nodes.clearRetainingCapacity();
    self.edges.clearRetainingCapacity();
    self.accesses.clearRetainingCapacity();
    self.slots.clearRetainingCapacity();
    self.ranges.clearRetainingCapacity();
    // `size_classes` keeps its entries (and their storage) past the classes
    // in use; `assignSlots` empties each class it takes into use.
    self.class_of_size.clearRetainingCapacity();
}
/// Intern a local in the compact procedure domain.
pub fn local(self: *Self, id: LocalId) Allocator.Error!u32 {
    const entry = try self.local_indices.getOrPut(id);
    if (entry.found_existing) return entry.value_ptr.*;
    const index: u32 = @intCast(self.values.items.len);
    errdefer _ = self.local_indices.remove(id);
    try self.values.append(self.allocator, .{ .local = id, .representative = index });
    entry.value_ptr.* = index;
    return index;
}
/// The index of an interned local.
pub fn localIndex(self: *const Self, id: LocalId) ?u32 {
    return self.local_indices.get(id);
}
/// Add an instruction-selection region. Reads and writes in one region overlap.
pub fn node(self: *Self) Allocator.Error!u32 {
    const index: u32 = @intCast(self.nodes.items.len);
    try self.nodes.append(self.allocator, .{});
    return index;
}
/// Record a runtime successor, including back edges.
pub fn edge(self: *Self, from: u32, to: u32) Allocator.Error!void {
    const index: u32 = @intCast(self.edges.items.len);
    try self.edges.append(self.allocator, .{ .from = from, .to = to, .next_succ = self.nodes.items[from].succ, .next_pred = self.nodes.items[to].pred });
    self.nodes.items[from].succ = .some(index);
    self.nodes.items[from].succ_count += 1;
    self.nodes.items[to].pred = .some(index);
    self.nodes.items[to].pred_count += 1;
}
/// Record an explicit local access. A write kills only that local's old value.
pub fn access(self: *Self, at: u32, id: LocalId, read: bool, write: bool) Allocator.Error!void {
    const index = try self.local(id);
    try self.accesses.append(self.allocator, .{ .node = at, .value = index, .read = read, .write = write });
    if (write) self.values.items[index].definitions += 1;
}
/// Resolve and compress a proven alias chain.
pub fn representative(self: *Self, index: u32) u32 {
    var root = index;
    while (self.values.items[root].representative != root) root = self.values.items[root].representative;
    var current = index;
    while (current != root) {
        const next = self.values.items[current].representative;
        self.values.items[current].representative = root;
        current = next;
    }
    return root;
}

/// Add the runtime control-flow graph of the procedure body rooted at `root`:
/// one node per reachable statement, and every runtime successor edge, back
/// edges included. A join declaration has no edge to its body, which is
/// entered only through jumps, and a switch has none to its continuation,
/// which its branches reach themselves. Each pattern-match arm adds one node,
/// between the match and the arm's body, that writes the arm's captures: they
/// are written on the successful edge only.
///
/// Accesses come from the shared LIR read/definition inventories, for the
/// locals `extra.tracks(local)` accepts. `extra.statement(plan, at, stmt)` then
/// adds a backend's own explicit accesses for each statement. Every planned
/// statement is appended to `planned`, which owns this plan's allocator, so
/// the caller can empty `indexes` with `Indexes.clear` afterwards.
pub fn addProcGraph(
    self: *Self,
    store: *const LirStore,
    indexes: *Indexes,
    root: CFStmtId,
    planned: *std.ArrayList(CFStmtId),
    extra: anytype,
) Allocator.Error!void {
    const Context = struct {
        plan: *Self,
        at: u32,
        extra: @TypeOf(extra),
        failure: ?Allocator.Error = null,

        fn read(ctx: *@This(), id: LocalId) void {
            ctx.note(id, true, false);
        }
        fn write(ctx: *@This(), id: LocalId) void {
            ctx.note(id, false, true);
        }
        fn note(ctx: *@This(), id: LocalId, reads: bool, writes: bool) void {
            if (ctx.failure != null or !ctx.extra.tracks(id)) return;
            ctx.plan.access(ctx.at, id, reads, writes) catch |err| {
                ctx.failure = err;
            };
        }
    };
    var successors: std.ArrayList(CFStmtId) = .empty;
    defer successors.deinit(self.allocator);
    const joins = &indexes.joins;
    std.debug.assert(joins.count() == 0);
    _ = try self.stmtNode(indexes, planned, root);
    var cursor: usize = 0;
    while (cursor < planned.items.len) : (cursor += 1) {
        const id = planned.items[cursor];
        const at = indexes.nodeOf(id).?;
        const stmt = store.getCFStmt(id);
        var ctx = Context{ .plan = self, .at = at, .extra = extra };
        body_clone.forEachStmtRead(store, stmt, &ctx, Context.read);
        // Join parameters are declarations, not writes at the join's entry.
        // Pattern captures are written on the successful edge only.
        switch (stmt) {
            .join => |j| {
                try joins.put(j.id, j.body);
            },
            .str_match, .str_match_set => {},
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
            .store_struct,
            .store_tag,
            .set_local,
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
            .jump,
            .ret,
            .crash,
            => body_clone.forEachStmtDef(store, stmt, &ctx, Context.write),
        }
        if (ctx.failure) |err| return err;
        try extra.statement(self, at, stmt);
        successors.clearRetainingCapacity();
        switch (stmt) {
            .join => |j| {
                _ = try self.stmtNode(indexes, planned, j.body);
                try successors.append(self.allocator, j.remainder);
            },
            .switch_stmt => |s| {
                const branches = store.getCFSwitchBranches(s.branches);
                for (0..branches.len) |i| try successors.append(self.allocator, LirStore.GuardedList.at(branches, i).body);
                try successors.append(self.allocator, s.default_branch);
            },
            .str_match => |s| {
                const capture = try self.captureNode(store, at, s.source, store.stmtRow(s.data).steps, extra);
                const next = try self.stmtNode(indexes, planned, s.on_match);
                try self.edge(capture, next);
                try successors.append(self.allocator, s.on_miss);
            },
            .str_match_set => |s| {
                const arms = store.getStrMatchArms(s.arms);
                for (0..arms.len) |i| {
                    const arm = LirStore.GuardedList.at(arms, i);
                    const capture = try self.captureNode(store, at, s.source, arm.steps, extra);
                    const next = try self.stmtNode(indexes, planned, arm.on_match);
                    try self.edge(capture, next);
                }
                try successors.append(self.allocator, s.on_miss);
            },
            .jump => {}, // Resolved after every join has been declared.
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
            .store_struct,
            .store_tag,
            .set_local,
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
            .switch_initialized_payload,
            .ret,
            .crash,
            => try body_clone.appendSuccessors(store, &successors, id, self.allocator),
        }
        for (successors.items) |next| {
            const to = try self.stmtNode(indexes, planned, next);
            try self.edge(at, to);
        }
    }
    for (planned.items) |id| {
        const stmt = store.getCFStmt(id);
        if (stmt == .jump) {
            try self.edge(indexes.nodeOf(id).?, indexes.nodeOf(joins.get(stmt.jump.target).?).?);
        }
    }
}

fn stmtNode(self: *Self, indexes: *Indexes, planned: *std.ArrayList(CFStmtId), stmt: CFStmtId) Allocator.Error!u32 {
    if (indexes.nodeOf(stmt)) |index| return index;
    try planned.ensureUnusedCapacity(self.allocator, 1);
    const index = try self.node();
    try indexes.setNode(stmt, index);
    planned.appendAssumeCapacity(stmt);
    return index;
}

fn captureNode(self: *Self, store: *const LirStore, at: u32, source: LocalId, steps: LIR.StrMatchStepSpan, extra: anytype) Allocator.Error!u32 {
    const capture_node = try self.node();
    try self.edge(at, capture_node);
    if (extra.tracks(source)) try self.access(capture_node, source, true, false);
    const captures = store.getStrMatchSteps(steps);
    for (0..captures.len) |i| switch (LirStore.GuardedList.at(captures, i).capture) {
        .discard => {},
        .view => |view| if (extra.tracks(view)) {
            try self.access(capture_node, view, false, true);
            self.values.items[try self.local(view)].mutable = true;
        },
    };
    return capture_node;
}

fn appendBlock(self: *Self, blocks: *std.ArrayList(Block), first: u32, position: *u32) Allocator.Error!void {
    const index: u32 = @intCast(blocks.items.len);
    const start = position.*;
    var current = first;
    while (true) {
        const n = &self.nodes.items[current];
        n.block = .some(index);
        n.position = position.*;
        position.* += 1;
        if (n.succ_count != 1) break;
        const next = self.edges.items[n.succ.get().?].to;
        if (self.nodes.items[next].pred_count != 1 or self.nodes.items[next].block != .none) break;
        current = next;
    }
    try blocks.append(self.allocator, .{ .first = first, .start = start, .end = position.* });
}
fn accessLess(self: *Self, a: Access, b: Access) bool {
    if (a.value != b.value) return a.value < b.value;
    return self.nodes.items[a.node].position < self.nodes.items[b.node].position;
}
fn rangeLess(_: void, a: Range, b: Range) bool {
    return a.start < b.start;
}
/// Sort and merge `ranges` in place; returns how many remain.
fn compactRanges(ranges: []Range) usize {
    std.mem.sort(Range, ranges, {}, rangeLess);
    var count: usize = 0;
    for (ranges) |r| {
        if (count > 0 and r.start <= ranges[count - 1].end) {
            ranges[count - 1].end = @max(r.end, ranges[count - 1].end);
        } else {
            ranges[count] = r;
            count += 1;
        }
    }
    return count;
}
/// The block graph of a procedure, its loop-nesting forest, and each loop's
/// position coverage.
const BlockStructure = struct {
    succ_starts: []u32,
    succs: []u32,
    pred_starts: []u32,
    preds: []u32,
    forest: LoopForest,
    /// Every loop's entering blocks: its header's predecessors outside it,
    /// then its side entries.
    entry_starts: []u32,
    entries: []u32,
    /// Blocks ordered by their innermost loop's loop-tree position (blocks in
    /// no loop last), so each loop's blocks are one contiguous run.
    blocks_by_loop: []u32,
    /// The span of positions a loop's blocks cover, and whether they cover it
    /// without gaps.
    first_position: []u32,
    end_position: []u32,
    contiguous: []bool,

    /// Everything is allocated in `allocator`, which frees it all at once.
    fn init(plan: *Self, allocator: Allocator, blocks: []Block) Allocator.Error!BlockStructure {
        const count = blocks.len;
        const succ_starts = try allocator.alloc(u32, count + 1);
        const pred_starts = try allocator.alloc(u32, count + 1);
        @memset(succ_starts, 0);
        @memset(pred_starts, 0);
        for (blocks, 0..) |block, index| {
            const last_node = plan.lastNodeOf(block);
            var next_edge = plan.nodes.items[last_node].succ.get();
            while (next_edge) |edge_index| : (next_edge = plan.edges.items[edge_index].next_succ.get()) {
                const target = plan.nodes.items[plan.edges.items[edge_index].to].blockIndex();
                succ_starts[index + 1] += 1;
                pred_starts[target + 1] += 1;
            }
        }
        for (1..count + 1) |index| {
            succ_starts[index] += succ_starts[index - 1];
            pred_starts[index] += pred_starts[index - 1];
        }
        const succs = try allocator.alloc(u32, succ_starts[count]);
        const preds = try allocator.alloc(u32, pred_starts[count]);
        {
            const succ_fill = try allocator.dupe(u32, succ_starts[0..count]);
            const pred_fill = try allocator.dupe(u32, pred_starts[0..count]);
            for (blocks, 0..) |block, index| {
                const last_node = plan.lastNodeOf(block);
                var next_edge = plan.nodes.items[last_node].succ.get();
                while (next_edge) |edge_index| : (next_edge = plan.edges.items[edge_index].next_succ.get()) {
                    const target = plan.nodes.items[plan.edges.items[edge_index].to].blockIndex();
                    succs[succ_fill[index]] = target;
                    succ_fill[index] += 1;
                    preds[pred_fill[target]] = @intCast(index);
                    pred_fill[target] += 1;
                }
            }
        }
        const forest = try LoopForest.build(allocator, succ_starts, succs, pred_starts, preds);
        const loop_count = forest.loops.len;

        // Side entries, by loop.
        const SideEntry = struct { loop: u32, pred: u32 };
        var side: std.ArrayList(SideEntry) = .empty;
        for (0..count) |target_index| {
            for (preds[pred_starts[target_index]..pred_starts[target_index + 1]]) |pred| {
                var cursor = forest.innermostOf(target_index);
                while (cursor) |loop| : (cursor = forest.loops[loop].parent.get()) {
                    if (forest.containsNode(loop, pred)) break;
                    if (forest.loops[loop].header != target_index) try side.append(allocator, .{ .loop = loop, .pred = pred });
                }
            }
        }
        std.mem.sort(SideEntry, side.items, {}, struct {
            fn lessThan(_: void, lhs: SideEntry, rhs: SideEntry) bool {
                return lhs.loop < rhs.loop;
            }
        }.lessThan);
        var entry_list: std.ArrayList(u32) = .empty;
        const entry_starts = try allocator.alloc(u32, loop_count + 1);
        {
            var cursor: usize = 0;
            for (0..loop_count) |loop| {
                entry_starts[loop] = @intCast(entry_list.items.len);
                const header = forest.loops[loop].header;
                for (preds[pred_starts[header]..pred_starts[header + 1]]) |pred| {
                    if (!forest.containsNode(@intCast(loop), pred)) try entry_list.append(allocator, pred);
                }
                while (cursor < side.items.len and side.items[cursor].loop == loop) : (cursor += 1) {
                    try entry_list.append(allocator, side.items[cursor].pred);
                }
            }
            entry_starts[loop_count] = @intCast(entry_list.items.len);
        }
        const entries = try entry_list.toOwnedSlice(allocator);

        // Blocks grouped by loop-tree position, and each loop's coverage.
        const blocks_by_loop = try allocator.alloc(u32, count);
        for (blocks_by_loop, 0..) |*slot, index| slot.* = @intCast(index);
        const LoopOrder = struct {
            forest: *const LoopForest,
            fn key(ctx: @This(), block: u32) u64 {
                // A block in no loop sorts after every loop's blocks.
                const position: u64 = if (ctx.forest.innermostOf(block)) |loop| ctx.forest.loops[loop].enter else std.math.maxInt(u32);
                return (position << 32) | block;
            }
            fn lessThan(ctx: @This(), lhs: u32, rhs: u32) bool {
                return key(ctx, lhs) < key(ctx, rhs);
            }
        };
        std.mem.sort(u32, blocks_by_loop, LoopOrder{ .forest = &forest }, LoopOrder.lessThan);

        // Lay the blocks out in that order, so every loop's positions are one
        // interval. Lifetimes overlap exactly when they share a node, so the
        // order of blocks does not change which values interfere.
        {
            var position: u32 = 0;
            for (blocks_by_loop) |block_index| {
                const block = &blocks[block_index];
                const start = position;
                var current = block.first;
                while (true) {
                    const n = &plan.nodes.items[current];
                    const next_in_block: ?u32 = if (n.succ_count == 1) blk: {
                        const next = plan.edges.items[n.succ.get().?].to;
                        const next_node = plan.nodes.items[next];
                        break :blk if (next_node.block == n.block and next_node.position == n.position + 1) next else null;
                    } else null;
                    n.position = position;
                    position += 1;
                    current = next_in_block orelse break;
                }
                block.start = start;
                block.end = position;
            }
        }
        const first_position = try allocator.alloc(u32, loop_count);
        const end_position = try allocator.alloc(u32, loop_count);
        const contiguous = try allocator.alloc(bool, loop_count);
        {
            const covered = try allocator.alloc(u64, loop_count);
            @memset(first_position, std.math.maxInt(u32));
            @memset(end_position, 0);
            @memset(covered, 0);
            for (blocks, 0..) |block, index| {
                const loop = forest.innermostOf(index) orelse continue;
                first_position[loop] = @min(first_position[loop], block.start);
                end_position[loop] = @max(end_position[loop], block.end);
                covered[loop] += block.end - block.start;
            }
            var order = loop_count;
            while (order > 0) {
                order -= 1;
                const loop = forest.preorder[order];
                const parent = forest.loops[loop].parent.get() orelse continue;
                first_position[parent] = @min(first_position[parent], first_position[loop]);
                end_position[parent] = @max(end_position[parent], end_position[loop]);
                covered[parent] += covered[loop];
            }
            for (0..loop_count) |loop| contiguous[loop] = covered[loop] == end_position[loop] - first_position[loop];
        }

        return .{
            .succ_starts = succ_starts,
            .succs = succs,
            .pred_starts = pred_starts,
            .preds = preds,
            .forest = forest,
            .entry_starts = entry_starts,
            .entries = entries,
            .blocks_by_loop = blocks_by_loop,
            .first_position = first_position,
            .end_position = end_position,
            .contiguous = contiguous,
        };
    }

    fn blockPreds(self: *const BlockStructure, block: u32) []const u32 {
        return self.preds[self.pred_starts[block]..self.pred_starts[block + 1]];
    }

    fn loopEntries(self: *const BlockStructure, loop: u32) []const u32 {
        return self.entries[self.entry_starts[loop]..self.entry_starts[loop + 1]];
    }

    /// The first index of `blocks_by_loop` whose block's innermost loop is at
    /// or after loop-tree position `order`.
    fn firstBlockFrom(self: *const BlockStructure, order: u32) usize {
        var low: usize = 0;
        var high: usize = self.blocks_by_loop.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            const position = if (self.forest.innermostOf(self.blocks_by_loop[mid])) |loop| self.forest.loops[loop].enter else std.math.maxInt(u32);
            if (position < order) low = mid + 1 else high = mid;
        }
        return low;
    }

    /// Append every position a loop's blocks cover.
    fn appendCoverage(self: *const BlockStructure, allocator: Allocator, loop: u32, blocks: []const Block, ranges: *std.ArrayList(Range)) Allocator.Error!void {
        if (self.contiguous[loop]) {
            try ranges.append(allocator, .{ .start = self.first_position[loop], .end = self.end_position[loop] });
            return;
        }
        const run_start = self.firstBlockFrom(self.forest.loops[loop].enter);
        const run_end = self.firstBlockFrom(self.forest.loops[loop].exit + 1);
        for (self.blocks_by_loop[run_start..run_end]) |block| {
            try ranges.append(allocator, .{ .start = blocks[block].start, .end = blocks[block].end });
        }
    }
};

/// Which loops write a value: the sorted loop-tree positions of the loops
/// holding its writes.
const Transparency = struct {
    forest: *const LoopForest,
    write_enters: []const u32,

    fn holdsWrite(self: Transparency, loop: u32) bool {
        const enter = self.forest.loops[loop].enter;
        const exit = self.forest.loops[loop].exit;
        // The first write position at or after `enter`.
        var low: usize = 0;
        var high: usize = self.write_enters.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (self.write_enters[mid] < enter) low = mid + 1 else high = mid;
        }
        return low < self.write_enters.len and self.write_enters[low] <= exit;
    }

    fn transparent(self: Transparency, loop: u32) bool {
        return !self.holdsWrite(loop);
    }

    /// The largest loop around `innermost` (a block's innermost loop) that
    /// holds none of the value's writes, or none.
    fn outermost(self: Transparency, innermost_or_null: ?u32) ?u32 {
        const innermost = innermost_or_null orelse return null;
        if (self.holdsWrite(innermost)) return null;
        return self.forest.outermostWhile(innermost, self, transparent);
    }
};

fn lastNodeOf(self: *const Self, block: Block) u32 {
    var current = block.first;
    while (true) {
        const n = self.nodes.items[current];
        if (n.succ_count != 1) return current;
        const next = self.edges.items[n.succ.get().?].to;
        if (self.nodes.items[next].block != n.block or self.nodes.items[next].position != n.position + 1) return current;
        current = next;
    }
}

/// Validate proposed alias representatives against independent local lifetimes.
/// The caller admits only equal-representation, single-definition aliases and
/// sources with at most one definition. Cycles and snapshots live across their
/// ultimate owner's definition keep independent storage. Unioning the accepted
/// aliases' ranges then gives each owner its complete storage lifetime without
/// solving the control-flow graph a second time.
/// Set physical sizes and call `assignSlots` after this operation.
pub fn solveAliasLifetimes(self: *Self, entry: u32) Allocator.Error!void {
    const aliases = try self.prepareAliases();
    defer if (aliases) |items| self.allocator.free(items);
    try self.solveLifetimes();
    if (aliases) |items| try self.applyAliases(entry, items);
}

/// Extend already-solved lifetimes through the caller's proposed aliases.
/// Pointer slots can consume the independent ranges first; backing storage
/// then consumes their owner unions without rebuilding or solving the CFG.
pub fn extendAliasLifetimes(self: *Self, entry: u32) Allocator.Error!void {
    const aliases = try self.prepareAliases() orelse return;
    defer self.allocator.free(aliases);
    try self.applyAliases(entry, aliases);
}

const Alias = struct {
    source: u32,
    state: enum { pending, visiting, resolved },
    start: usize = 0,
    end: usize = 0,
    definition: ?u32 = null,
};

fn prepareAliases(self: *Self) Allocator.Error!?[]Alias {
    var has_candidates = false;
    for (self.values.items, 0..) |*value, i| {
        has_candidates = has_candidates or value.representative != i;
        // Even externally allocated parameters participate in the proof.
        value.size = 1;
    }
    if (!has_candidates) return null;

    const aliases = try self.allocator.alloc(Alias, self.values.items.len);
    for (self.values.items, 0..) |*v, i| {
        aliases[i] = .{ .source = v.representative, .state = if (v.representative == i) .resolved else .pending };
        v.representative = @intCast(i);
    }
    return aliases;
}

fn applyAliases(self: *Self, entry: u32, aliases: []Alias) Allocator.Error!void {
    const accesses = self.sortedAccesses();
    var begin: usize = 0;
    while (begin < accesses.len) {
        const value = accesses[begin].value;
        var end = begin;
        while (end < accesses.len and accesses[end].value == value) : (end += 1) {
            if (accesses[end].write) aliases[value].definition = accesses[end].node;
        }
        aliases[value].start = begin;
        aliases[value].end = end;
        begin = end;
    }
    var work: std.ArrayList(u32) = .empty;
    defer work.deinit(self.allocator);
    var any_alias = false;
    for (aliases, 0..) |*candidate, i| {
        if (candidate.state != .pending) continue;
        var cursor: u32 = @intCast(i);
        while (aliases[cursor].state == .pending) {
            aliases[cursor].state = .visiting;
            try work.append(self.allocator, cursor);
            cursor = aliases[cursor].source;
        }
        if (aliases[cursor].state == .visiting) {
            // A cycle has no independently defined storage owner.
            for (work.items) |index| aliases[index].state = .resolved;
            work.clearRetainingCapacity();
            continue;
        }
        while (work.pop()) |index| {
            const alias = &aliases[index];
            const owner = self.values.items[alias.source].representative;
            const reads = accesses[alias.start..alias.end];
            const crosses_definition = if (aliases[owner].definition) |definition|
                self.liveIn(index, reads, definition)
            else
                false;
            if (!self.liveIn(index, reads, entry) and !crosses_definition) {
                self.values.items[index].representative = owner;
                any_alias = true;
            }
            alias.state = .resolved;
        }
    }
    if (!any_alias) return;

    const OwnedRange = struct {
        owner: u32,
        range: Range,
        fn less(_: void, a: @This(), b: @This()) bool {
            if (a.owner != b.owner) return a.owner < b.owner;
            return a.range.start < b.range.start;
        }
    };
    const owned = try self.allocator.alloc(OwnedRange, self.ranges.items.len);
    defer self.allocator.free(owned);
    var count: usize = 0;
    for (self.values.items) |v| {
        for (self.ranges.items[v.range_start..][0..v.range_len]) |range| {
            owned[count] = .{ .owner = v.representative, .range = range };
            count += 1;
        }
    }
    std.debug.assert(count == owned.len);
    std.mem.sort(OwnedRange, owned, {}, OwnedRange.less);
    self.ranges.clearRetainingCapacity();
    for (self.values.items) |*v| {
        v.range_start = 0;
        v.range_len = 0;
    }
    for (owned) |item| {
        const value = &self.values.items[item.owner];
        if (value.range_len == 0) value.range_start = std.math.cast(u32, self.ranges.items.len) orelse return error.OutOfMemory;
        if (value.range_len != 0 and item.range.start <= self.ranges.items[self.ranges.items.len - 1].end) {
            const last = &self.ranges.items[self.ranges.items.len - 1];
            last.end = @max(last.end, item.range.end);
        } else {
            // Coalescing cannot add more ranges than the independent solve.
            self.ranges.appendAssumeCapacity(item.range);
            value.range_len = std.math.add(u32, value.range_len, 1) catch return error.OutOfMemory;
        }
    }
    // Keep the solved access inventory in the same storage domain as its
    // ranges, so live-in and lifetime-boundary queries remain valid too.
    self.resolveAliasAccesses();
    std.mem.sort(Access, self.accesses.items, self, accessLess);
}

fn resolveAliasAccesses(self: *Self) void {
    for (self.accesses.items) |*a| {
        const root = self.representative(a.value);
        if (root != a.value and a.write) switch (self.values.items[a.value].alias_definition) {
            .reads => {
                a.write = false;
                a.read = true;
            },
            .writes => {},
            .updates => a.read = true,
        };
        a.value = root;
    }
}

/// Solve exact read-before-write lifetimes and assign reusable physical slots.
/// `size == 0` values have externally assigned storage or no represented bytes.
pub fn solve(self: *Self) Allocator.Error!void {
    try self.solveLifetimes();
    try self.assignSlots();
}

/// Solve exact read-before-write lifetimes without assigning slots. Each
/// value whose `size` is nonzero gets its sorted, disjoint `liveRanges`; the
/// accesses end up sorted by value, then position.
pub fn solveLifetimes(self: *Self) Allocator.Error!void {
    const blocks = &self.blocks;
    blocks.clearRetainingCapacity();
    var position: u32 = 0;
    for (self.nodes.items, 0..) |n, i| {
        if (n.block != .none) continue;
        if (n.pred_count == 1 and self.nodes.items[self.edges.items[n.pred.get().?].from].succ_count == 1) continue;
        try self.appendBlock(blocks, @intCast(i), &position);
    }
    // A component consisting entirely of a cycle has no distinguished entry.
    for (self.nodes.items, 0..) |n, i| if (n.block == .none) {
        try self.appendBlock(blocks, @intCast(i), &position);
    };
    self.resolveAliasAccesses();
    // A procedure that is one block no edge enters has no loop and no block
    // edge to propagate along, so the in-block scan is its whole solution.
    if (blocks.items.len == 1 and self.nodes.items[blocks.items[0].first].pred_count == 0) {
        std.mem.sort(Access, self.accesses.items, self, accessLess);
        return self.solveSingleBlockLifetimes();
    }
    // The block structure lays out positions, which order the accesses.
    defer _ = self.structure_arena.reset(.retain_capacity);
    const structure = try BlockStructure.init(self, self.structure_arena.allocator(), blocks.items);
    std.mem.sort(Access, self.accesses.items, self, accessLess);
    try self.block_states.resize(self.allocator, blocks.items.len);
    const states = self.block_states.items;
    @memset(states, .{});
    try self.loop_epochs.ensureLen(self.allocator, structure.forest.loops.len);
    const loop_epochs = &self.loop_epochs;
    const work = &self.units;
    work.clearRetainingCapacity();
    const write_loops = &self.write_loops;
    write_loops.clearRetainingCapacity();
    const ranges = &self.ranges;
    std.debug.assert(ranges.items.len == 0);
    var begin: usize = 0;
    while (begin < self.accesses.items.len) {
        const value = self.accesses.items[begin].value;
        var end = begin;
        while (end < self.accesses.items.len and self.accesses.items[end].value == value) : (end += 1) {}
        defer begin = end;
        if (self.values.items[value].size == 0) continue;
        loop_epochs.reset();
        const range_start = ranges.items.len;

        // The loop-tree positions of the loops holding the value's writes:
        // a loop is transparent to the value when none lies within it.
        write_loops.clearRetainingCapacity();
        for (self.accesses.items[begin..end]) |a| {
            if (!a.write) continue;
            if (structure.forest.innermostOf(self.nodes.items[a.node].blockIndex())) |loop| try write_loops.append(self.allocator, structure.forest.loops[loop].enter);
        }
        std.mem.sort(u32, write_loops.items, {}, std.sort.asc(u32));
        const transparency = Transparency{ .forest = &structure.forest, .write_enters = write_loops.items };

        var b = begin;
        while (b < end) {
            const block = self.nodes.items[self.accesses.items[b].node].blockIndex();
            var e = b;
            while (e < end and self.nodes.items[self.accesses.items[e].node].blockIndex() == block) : (e += 1) {}
            const scan = try self.scanBlockAccesses(self.accesses.items[b..e]);
            states[block] = .{ .epoch = .some(value), .last_write = .of(scan.last_write) };
            if (scan.needed_until) |limit| {
                try ranges.append(self.allocator, .{ .start = blocks.items[block].start, .end = limit });
                if (transparency.outermost(structure.forest.innermostOf(block))) |loop| {
                    if (!loop_epochs.testAndInsert(loop)) {
                        try work.append(self.allocator, .{ .loop = true, .index = loop });
                    }
                } else {
                    try work.append(self.allocator, .{ .loop = false, .index = block });
                }
            }
            b = e;
        }
        while (work.pop()) |unit| {
            const entries = if (unit.loop)
                structure.loopEntries(unit.index)
            else
                structure.blockPreds(unit.index);
            if (unit.loop) try structure.appendCoverage(self.allocator, unit.index, blocks.items, ranges);
            for (entries) |pred| {
                if (transparency.outermost(structure.forest.innermostOf(pred))) |loop| {
                    if (loop_epochs.testAndInsert(loop)) continue;
                    try work.append(self.allocator, .{ .loop = true, .index = loop });
                    continue;
                }
                const state = &states[pred];
                if (state.epoch != OptionalU32.some(value)) state.* = .{ .epoch = .some(value) };
                if (state.propagated) continue;
                state.propagated = true;
                try ranges.append(self.allocator, .{ .start = state.last_write.get() orelse blocks.items[pred].start, .end = blocks.items[pred].end });
                if (state.last_write == .none) try work.append(self.allocator, .{ .loop = false, .index = pred });
            }
        }
        const range_len = compactRanges(ranges.items[range_start..]);
        ranges.shrinkRetainingCapacity(range_start + range_len);
        const v = &self.values.items[value];
        v.range_start = std.math.cast(u32, range_start) orelse return error.OutOfMemory;
        v.range_len = std.math.cast(u32, range_len) orelse return error.OutOfMemory;
    }
}

/// What scanning one block's accesses of a value found.
const BlockScan = struct {
    /// The end of the span from the block's start that a read no write in
    /// the block precedes needs, if there is such a read.
    needed_until: ?u32,
    /// The position of the block's last write of the value.
    last_write: ?u32,
};

/// Scan one value's accesses within one block, `run`, sorted by position:
/// append a range from each write to the last read it reaches.
fn scanBlockAccesses(self: *Self, run: []const Access) Allocator.Error!BlockScan {
    var scan: BlockScan = .{ .needed_until = null, .last_write = null };
    var cursor = run.len;
    while (cursor > 0) {
        cursor -= 1;
        const pos = self.nodes.items[run[cursor].node].position;
        var reads = run[cursor].read;
        var writes = run[cursor].write;
        while (cursor > 0 and self.nodes.items[run[cursor - 1].node].position == pos) {
            cursor -= 1;
            reads = reads or run[cursor].read;
            writes = writes or run[cursor].write;
        }
        if (writes) {
            if (scan.last_write == null) scan.last_write = pos;
            try self.ranges.append(self.allocator, .{ .start = pos, .end = scan.needed_until orelse pos + 1 });
            scan.needed_until = null;
        }
        if (reads and scan.needed_until == null) scan.needed_until = pos + 1;
    }
    return scan;
}

/// `solveLifetimes` for a procedure that is one block no edge enters, whose
/// positions are its nodes' order from zero and whose accesses are sorted:
/// each value's ranges are its block scan's, plus the span from the start to
/// a read that no write precedes.
fn solveSingleBlockLifetimes(self: *Self) Allocator.Error!void {
    const ranges = &self.ranges;
    std.debug.assert(ranges.items.len == 0);
    const accesses = self.accesses.items;
    var begin: usize = 0;
    while (begin < accesses.len) {
        const value = accesses[begin].value;
        var end = begin;
        while (end < accesses.len and accesses[end].value == value) : (end += 1) {}
        defer begin = end;
        if (self.values.items[value].size == 0) continue;
        const range_start = ranges.items.len;
        const scan = try self.scanBlockAccesses(accesses[begin..end]);
        if (scan.needed_until) |limit| try ranges.append(self.allocator, .{ .start = 0, .end = limit });
        const range_len = compactRanges(ranges.items[range_start..]);
        ranges.shrinkRetainingCapacity(range_start + range_len);
        const v = &self.values.items[value];
        v.range_start = std.math.cast(u32, range_start) orelse return error.OutOfMemory;
        v.range_len = std.math.cast(u32, range_len) orelse return error.OutOfMemory;
    }
}

/// A point where a solved value's storage begins or ends its lifetime, at the
/// entry of `node`.
pub const Boundary = struct {
    node: u32,
    value: u32,
    kind: Kind,

    /// Ends come first at one node: it may end a value's old lifetime and
    /// start its new one.
    pub const Kind = enum(u1) { end, start };
};

/// After `solveLifetimes`, append the lifetime boundaries of every solved
/// value that is not live on entry to `entry`, the procedure's first node. A
/// start lies at each node that writes the value without finding it live, and
/// an end at each node that does not find live a value some predecessor still
/// holds. Every access then lies within a lifetime on every path, and no start
/// lies where the value is needed. An end may also be reached along a path on
/// which the value has no lifetime.
pub fn appendLifetimeBoundaries(self: *const Self, entry: u32, out: *std.ArrayList(Boundary)) Allocator.Error!void {
    const position_nodes = try self.allocator.alloc(u32, self.nodes.items.len);
    defer self.allocator.free(position_nodes);
    for (self.nodes.items, 0..) |n, i| position_nodes[n.position] = @intCast(i);
    // Every block's last position, ascending. Only a block's last node can
    // have a successor other than the node at the next position.
    const block_lasts = try self.allocator.alloc(u32, self.blocks.items.len);
    defer self.allocator.free(block_lasts);
    {
        var count: usize = 0;
        for (position_nodes, 0..) |n, position| {
            if (self.blocks.items[self.nodeBlock(n)].end - 1 != position) continue;
            block_lasts[count] = @intCast(position);
            count += 1;
        }
        std.debug.assert(count == block_lasts.len);
    }
    const accesses = self.accesses.items;
    var begin: usize = 0;
    while (begin < accesses.len) {
        const value = accesses[begin].value;
        var end = begin;
        while (end < accesses.len and accesses[end].value == value) : (end += 1) {}
        defer begin = end;
        if (self.values.items[value].size == 0) continue;
        const lifetime = Lifetime{ .plan = self, .ranges = self.liveRanges(value), .accesses = accesses[begin..end] };
        // Some path reads the value before any write.
        if (lifetime.liveIn(entry)) continue;

        var i: usize = 0;
        while (i < lifetime.accesses.len) {
            const at = lifetime.accesses[i].node;
            var writes = false;
            while (i < lifetime.accesses.len and lifetime.accesses[i].node == at) : (i += 1) {
                writes = writes or lifetime.accesses[i].write;
            }
            if (!writes or lifetime.liveIn(at)) continue;
            try out.append(self.allocator, .{ .node = at, .value = value, .kind = .start });
            // Inside a block, `at`'s only predecessor is the node at the
            // previous position. If the value is occupied there, that node's
            // edge to `at` lies inside one of the value's ranges, where the
            // range scan below does not look.
            const position = self.nodePosition(at);
            if (position != self.blocks.items[self.nodeBlock(at)].start and lifetime.occupied(position - 1)) {
                try out.append(self.allocator, .{ .node = at, .value = value, .kind = .end });
            }
        }
        // Inside a range, a node that is not its block's last has one
        // successor, at the next position, which the range also covers. The
        // value is occupied there, so it is live in unless that node writes it
        // without reading it, which the access scan above handles. Only the
        // range's last position and the block exits before it remain.
        var k: usize = 0;
        for (lifetime.ranges) |range| {
            k += std.sort.lowerBound(u32, block_lasts[k..], range.start, orderU32);
            while (k < block_lasts.len and block_lasts[k] < range.end - 1) : (k += 1) {
                try self.appendLifetimeEnds(lifetime, value, position_nodes[block_lasts[k]], out);
            }
            try self.appendLifetimeEnds(lifetime, value, position_nodes[range.end - 1], out);
        }
    }
}

fn orderU32(key: u32, item: u32) std.math.Order {
    return std.math.order(key, item);
}

/// Append an end of `value`'s lifetime at each successor of `at` that does
/// not find it live.
fn appendLifetimeEnds(self: *const Self, lifetime: Lifetime, value: u32, at: u32, out: *std.ArrayList(Boundary)) Allocator.Error!void {
    var successors = self.nodeSuccessors(at);
    while (successors.next()) |successor| {
        if (!lifetime.liveIn(successor)) try out.append(self.allocator, .{ .node = successor, .value = value, .kind = .end });
    }
}

/// One solved value's lifetime.
const Lifetime = struct {
    plan: *const Self,
    /// Positions at which the value is live on entry or written.
    ranges: []const Range,
    /// The value's accesses, sorted by position.
    accesses: []const Access,

    /// Whether the value is needed on entry to `at`: it is occupied there,
    /// and not only because the node writes it without reading it.
    fn liveIn(self: Lifetime, at: u32) bool {
        const position = self.plan.nodePosition(at);
        if (!self.occupied(position)) return false;
        var low: usize = 0;
        var high: usize = self.accesses.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (self.plan.nodePosition(self.accesses[mid].node) < position) low = mid + 1 else high = mid;
        }
        var reads = false;
        var writes = false;
        while (low < self.accesses.len and self.accesses[low].node == at) : (low += 1) {
            reads = reads or self.accesses[low].read;
            writes = writes or self.accesses[low].write;
        }
        return reads or !writes;
    }

    fn occupied(self: Lifetime, position: u32) bool {
        if (@import("builtin").mode == .debug) lifetime_probes.increment();
        var low: usize = 0;
        var high: usize = self.ranges.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            if (self.ranges[mid].end <= position) low = mid + 1 else high = mid;
        }
        return low < self.ranges.len and self.ranges[low].start <= position;
    }
};

/// After `solveLifetimes`, every recorded access, sorted by value and then by
/// position.
pub fn sortedAccesses(self: *const Self) []const Access {
    return self.accesses.items;
}

/// After `solveLifetimes`, whether `value` is needed on entry to `at`: some
/// path from the entry of `at` reads it before writing it. `value_accesses`
/// is the value's run of `sortedAccesses`.
pub fn liveIn(self: *const Self, value: u32, value_accesses: []const Access, at: u32) bool {
    const lifetime = Lifetime{ .plan = self, .ranges = self.liveRanges(value), .accesses = value_accesses };
    return lifetime.liveIn(at);
}

/// After `solveLifetimes`, the straight-line block holding `at`: a block is
/// entered only at its first node and runs its nodes in position order.
pub fn nodeBlock(self: *const Self, at: u32) u32 {
    return self.nodes.items[at].blockIndex();
}

/// The positions at which a solved value is occupied: where it is live on
/// entry, plus where it is written.
pub fn liveRanges(self: *const Self, value: u32) []const Range {
    const v = self.values.items[value];
    return self.ranges.items[v.range_start..][0..v.range_len];
}

/// A node's position in the solved layout.
pub fn nodePosition(self: *const Self, at: u32) u32 {
    return self.nodes.items[at].position;
}

/// A node's runtime successors.
pub fn nodeSuccessors(self: *const Self, at: u32) SuccessorIterator {
    return .{ .plan = self, .edge = self.nodes.items[at].succ };
}

/// Walks one node's runtime successors.
pub const SuccessorIterator = struct {
    plan: *const Self,
    edge: OptionalU32,

    pub fn next(self: *SuccessorIterator) ?u32 {
        const e = self.plan.edges.items[self.edge.get() orelse return null];
        self.edge = e.next_succ;
        return e.to;
    }
};
const Busy = struct { end: u32, slot: u32 };
fn busyOrder(_: void, a: Busy, b: Busy) std.math.Order {
    return std.math.order(a.end, b.end);
}
const SizeClass = struct {
    busy: std.PriorityQueue(Busy, void, busyOrder),
    available: std.ArrayList(u32) = .empty,

    fn deinit(self: *SizeClass, allocator: Allocator) void {
        self.busy.deinit(allocator);
        self.available.deinit(allocator);
    }
};
fn valueLess(self: *Self, a: u32, b: u32) bool {
    const x = self.liveRanges(a)[0].start;
    const y = self.liveRanges(b)[0].start;
    return if (x == y) a < b else x < y;
}
/// Discard only placement, preserving the CFG and solved lifetimes for another
/// storage domain. Ordinary single-domain users do not pay for a second reset.
pub fn resetSlots(self: *Self) void {
    self.slots.clearRetainingCapacity();
    self.class_of_size.clearRetainingCapacity();
    for (self.values.items) |*value| value.slot = .none;
}

/// Assign physical storage to the already solved nonzero-sized values.
pub fn assignSlots(self: *Self) Allocator.Error!void {
    std.debug.assert(self.slots.items.len == 0);
    const order = &self.slot_order;
    order.clearRetainingCapacity();
    for (self.values.items, 0..) |v, i| if (v.range_len != 0 and v.size != 0) {
        try order.append(self.allocator, @intCast(i));
    };
    std.mem.sort(u32, order.items, self, valueLess);
    std.debug.assert(self.class_of_size.count() == 0);
    // Each slot's reservations. Every live range of every ordered value gets
    // exactly one node, so the nodes are one block that lives only while
    // slots are assigned.
    const reservations = &self.reservations;
    reservations.clearRetainingCapacity();
    var node_count: usize = 0;
    for (order.items) |index| node_count += self.values.items[index].range_len;
    // When every value is one interval, a slot leaves its class's busy queue
    // only once its last reservation has ended, so every available slot is
    // free from the value's start on and the last one is the one chosen:
    // its reservations need no record.
    const intervals_only = node_count == order.items.len;
    if (!intervals_only) try self.reservation_nodes.resize(self.allocator, node_count);
    var next_node: usize = 0;
    for (order.items) |index| {
        const value = &self.values.items[index];
        const ranges = self.liveRanges(index);
        const start = ranges[0].start;
        const entry = try self.class_of_size.getOrPut(self.allocator, value.size);
        if (!entry.found_existing) {
            // Classes past those in use hold an earlier procedure's storage.
            const class_index = self.class_of_size.count() - 1;
            if (class_index == self.size_classes.items.len) {
                try self.size_classes.append(self.allocator, .{ .busy = std.PriorityQueue(Busy, void, busyOrder).initContext({}) });
            } else {
                self.size_classes.items[class_index].busy.clearRetainingCapacity();
                self.size_classes.items[class_index].available.clearRetainingCapacity();
            }
            entry.value_ptr.* = std.math.cast(u32, class_index) orelse return error.OutOfMemory;
        }
        const class = &self.size_classes.items[entry.value_ptr.*];
        while (class.busy.peek()) |busy| {
            if (busy.end > start) break;
            _ = class.busy.pop();
            try class.available.append(self.allocator, busy.slot);
        }
        const chosen = if (intervals_only) class.available.pop() else try self.takeReservableSlot(class, ranges);
        const slot_index = chosen orelse blk: {
            const next: u32 = @intCast(self.slots.items.len);
            try self.slots.append(self.allocator, .{ .size = value.size });
            if (!intervals_only) try reservations.append(self.allocator, .{});
            break :blk next;
        };
        if (!intervals_only) {
            const tree = &reservations.items[slot_index];
            for (ranges) |range| {
                const reservation = &self.reservation_nodes.items[next_node];
                next_node += 1;
                var slot_entry = tree.getEntryFor(range);
                std.debug.assert(slot_entry.node == null);
                slot_entry.set(reservation);
            }
        }
        value.slot = .some(slot_index);
        // The value's own first range is the slot's earliest live reservation:
        // an earlier one would have overlapped `start`.
        try class.busy.push(self.allocator, .{ .end = ranges[0].end, .slot = slot_index });
    }
}

/// Take the last available slot of `class` whose reservations leave `ranges`
/// free, moving each slot found occupied at the first range's start back to
/// the busy queue.
fn takeReservableSlot(self: *Self, class: *SizeClass, ranges: []const Range) Allocator.Error!?u32 {
    const start = ranges[0].start;
    var i = class.available.items.len;
    while (i > 0) {
        i -= 1;
        const slot_index = class.available.items[i];
        const tree = &self.reservations.items[slot_index];
        if (lastStartingBefore(tree, start + 1)) |covering| {
            if (covering.key.end > start) {
                _ = class.available.swapRemove(i);
                try class.busy.push(self.allocator, .{ .end = covering.key.end, .slot = slot_index });
                continue;
            }
        }
        if (reservationsOverlap(tree, ranges)) continue;
        _ = class.available.swapRemove(i);
        return slot_index;
    }
    return null;
}

/// The reservation with the greatest start below `limit`.
fn lastStartingBefore(tree: *const Reservations, limit: u32) ?*Reservations.Node {
    var best: ?*Reservations.Node = null;
    var current = tree.root;
    while (current) |reservation| {
        if (reservation.key.start < limit) {
            best = reservation;
            current = reservation.children[1];
        } else {
            current = reservation.children[0];
        }
    }
    return best;
}

/// Whether sorted, disjoint `ranges` intersect a slot's reservations. The
/// reservations are disjoint too, so only the last one starting before a
/// range's end can reach into it.
fn reservationsOverlap(tree: *const Reservations, ranges: []const Range) bool {
    for (ranges) |range| {
        const candidate = lastStartingBefore(tree, range.end) orelse continue;
        if (candidate.key.end > range.start) return true;
    }
    return false;
}

fn testLocal(index: u32) LocalId {
    return @fromBackingInt(@intCast(index));
}

// The oracle deliberately uses dense statement-level fixed-point equations,
// independent of the planner's block intervals and sparse backward traversal.
test "stack plan matches exact liveness on generated typed scalar graphs" {
    var rng = std.Random.DefaultPrng.init(0x11448);
    const random = rng.random();
    for (0..100) |iteration| {
        // Every fourth graph is one straight-line block, which the planner
        // solves without a block structure.
        const straight_line = iteration % 4 == 3;
        var plan = init(std.testing.allocator);
        defer plan.deinit();
        const count = 20;
        const locals_count = 7;
        var reads = @as([count]u8, @splat(0));
        var writes = @as([count]u8, @splat(0));
        var successors = @as([count]u32, @splat(0));
        for (0..count) |_| _ = try plan.node();
        for (0..locals_count) |i| {
            try plan.access(0, testLocal(@intCast(i)), false, true);
            writes[0] |= @as(u8, 1) << @intCast(i);
            plan.values.items[i].size = 8;
        }
        for (1..count) |i| {
            const a = random.uintLessThan(u3, locals_count);
            const b = random.uintLessThan(u3, locals_count);
            const result = random.uintLessThan(u3, locals_count);
            reads[i] = (@as(u8, 1) << a) | (@as(u8, 1) << b);
            writes[i] = @as(u8, 1) << result;
            try plan.access(@intCast(i), testLocal(a), true, false);
            try plan.access(@intCast(i), testLocal(b), true, false);
            try plan.access(@intCast(i), testLocal(result), false, true);
        }
        for (0..count - 1) |i| {
            try plan.edge(@intCast(i), @intCast(i + 1));
            successors[i] |= @as(u32, 1) << @intCast(i + 1);
            if (!straight_line and i > 0 and random.boolean()) {
                const next = 1 + random.uintLessThan(u32, count - 1);
                try plan.edge(@intCast(i), next);
                successors[i] |= @as(u32, 1) << @intCast(next);
            }
        }
        var live_in = @as([count]u8, @splat(0));
        var live_out = @as([count]u8, @splat(0));
        var changed = true;
        while (changed) {
            changed = false;
            for (0..count) |i| {
                var out: u8 = 0;
                for (0..count) |j| if (successors[i] & (@as(u32, 1) << @intCast(j)) != 0) {
                    out |= live_in[j];
                };
                const in = reads[i] | (out & ~writes[i]);
                changed = changed or in != live_in[i] or out != live_out[i];
                live_in[i] = in;
                live_out[i] = out;
            }
        }
        try plan.solve();
        for (0..count) |i| {
            const occupied = live_in[i] | live_out[i] | writes[i];
            for (0..locals_count) |v| {
                var planned_live = false;
                for (plan.liveRanges(@intCast(v))) |range| {
                    const pos = plan.nodes.items[i].position;
                    planned_live = planned_live or (range.start <= pos and pos < range.end);
                }
                const expected_live = occupied & (@as(u8, 1) << @intCast(v)) != 0;
                try std.testing.expectEqual(expected_live, planned_live);
                if (!expected_live) continue;
                for (v + 1..locals_count) |w| {
                    if (occupied & (@as(u8, 1) << @intCast(w)) != 0) {
                        try std.testing.expect(plan.values.items[v].slot != plan.values.items[w].slot);
                    }
                }
            }
        }
    }
}

// Executions are simulated against the same dense oracle: every access must
// find its value inside a lifetime, and no start may discard a needed value.
test "stack plan lifetime boundaries bracket every access on every path" {
    var rng = std.Random.DefaultPrng.init(0x12423);
    const random = rng.random();
    for (0..200) |_| {
        var plan = init(std.testing.allocator);
        defer plan.deinit();
        const count = 20;
        const locals_count = 7;
        var reads = @as([count]u8, @splat(0));
        var writes = @as([count]u8, @splat(0));
        var successors = @as([count]u32, @splat(0));
        for (0..count) |_| _ = try plan.node();
        for (0..count) |i| {
            if (random.boolean()) {
                const a = random.uintLessThan(u3, locals_count);
                reads[i] |= @as(u8, 1) << a;
                try plan.access(@intCast(i), testLocal(a), true, false);
            }
            if (random.boolean()) {
                const result = random.uintLessThan(u3, locals_count);
                writes[i] |= @as(u8, 1) << result;
                try plan.access(@intCast(i), testLocal(result), false, true);
            }
        }
        for (0..count - 1) |i| {
            if (random.uintLessThan(u8, 8) != 0) {
                try plan.edge(@intCast(i), @intCast(i + 1));
                successors[i] |= @as(u32, 1) << @intCast(i + 1);
            }
            if (random.boolean()) {
                const next = 1 + random.uintLessThan(u32, count - 1);
                if (successors[i] & (@as(u32, 1) << @intCast(next)) == 0) {
                    try plan.edge(@intCast(i), next);
                    successors[i] |= @as(u32, 1) << @intCast(next);
                }
            }
        }
        var live_in = @as([count]u8, @splat(0));
        var changed = true;
        while (changed) {
            changed = false;
            for (0..count) |i| {
                var out: u8 = 0;
                for (0..count) |j| if (successors[i] & (@as(u32, 1) << @intCast(j)) != 0) {
                    out |= live_in[j];
                };
                const in = reads[i] | (out & ~writes[i]);
                changed = changed or in != live_in[i];
                live_in[i] = in;
            }
        }
        for (plan.values.items) |*v| v.size = 8;
        try plan.solveLifetimes();
        var boundaries: std.ArrayList(Boundary) = .empty;
        defer boundaries.deinit(std.testing.allocator);
        try plan.appendLifetimeBoundaries(0, &boundaries);

        var bounded: u8 = 0;
        for (boundaries.items) |b| bounded |= @as(u8, 1) << @intCast(@backingInt(plan.values.items[b.value].local));
        // A value live on entry keeps its storage for the whole activation.
        try std.testing.expectEqual(@as(u8, 0), bounded & live_in[0]);
        for (boundaries.items) |b| {
            const bit = @as(u8, 1) << @intCast(@backingInt(plan.values.items[b.value].local));
            if (b.kind == .start) try std.testing.expect(live_in[b.node] & bit == 0);
        }

        for (0..50) |_| {
            var alive: u8 = 0;
            var holds: u8 = 0;
            var at: u32 = 0;
            for (0..3 * count) |_| {
                for ([_]Boundary.Kind{ .end, .start }) |kind| {
                    for (boundaries.items) |b| if (b.node == at and b.kind == kind) {
                        const bit = @as(u8, 1) << @intCast(@backingInt(plan.values.items[b.value].local));
                        switch (kind) {
                            .end => {
                                alive &= ~bit;
                                holds &= ~bit;
                            },
                            .start => {
                                try std.testing.expect(alive & bit == 0);
                                alive |= bit;
                                holds &= ~bit;
                            },
                        }
                    };
                }
                try std.testing.expectEqual(reads[at] & bounded, reads[at] & bounded & alive & holds);
                try std.testing.expectEqual(writes[at] & bounded, writes[at] & bounded & alive);
                holds |= writes[at];
                const options = successors[at];
                if (options == 0) break;
                var pick = random.uintLessThan(u32, @popCount(options));
                var next: u32 = 0;
                while (true) : (next += 1) {
                    if (options & (@as(u32, 1) << @intCast(next)) == 0) continue;
                    if (pick == 0) break;
                    pick -= 1;
                }
                at = next;
            }
        }
    }
}

test "stack plan reuses mutually exclusive branch storage" {
    var plan = init(std.testing.allocator);
    defer plan.deinit();
    for (0..5) |_| _ = try plan.node();
    try plan.edge(0, 1);
    try plan.edge(0, 3);
    try plan.edge(1, 2);
    try plan.edge(3, 4);
    try plan.access(1, testLocal(0), false, true);
    try plan.access(2, testLocal(0), true, false);
    try plan.access(3, testLocal(1), false, true);
    try plan.access(4, testLocal(1), true, false);
    for (plan.values.items) |*v| v.size = 32;
    try plan.solve();
    try std.testing.expectEqual(@as(usize, 1), plan.slots.items.len);
}

test "stack plan keeps alias storage live through the final alias read" {
    var plan = init(std.testing.allocator);
    defer plan.deinit();
    for (0..5) |_| _ = try plan.node();
    for (0..4) |i| try plan.edge(@intCast(i), @intCast(i + 1));
    try plan.access(0, testLocal(0), false, true);
    try plan.access(1, testLocal(0), true, false);
    try plan.access(1, testLocal(1), false, true);
    try plan.access(2, testLocal(2), false, true);
    try plan.access(3, testLocal(1), true, false);
    try plan.access(4, testLocal(2), true, false);
    for (plan.values.items) |*v| v.size = 8;
    plan.values.items[1].representative = 0;
    try plan.solve();
    try std.testing.expect(plan.values.items[0].slot != plan.values.items[2].slot);
}

test "stack plan reuses one lifetime solve for pointer and backing placements" {
    var plan = init(std.testing.allocator);
    defer plan.deinit();
    for (0..5) |_| _ = try plan.node();
    for (0..4) |i| try plan.edge(@intCast(i), @intCast(i + 1));
    try plan.access(0, testLocal(0), false, true);
    try plan.access(1, testLocal(0), true, false);
    try plan.access(1, testLocal(1), false, true);
    try plan.access(2, testLocal(2), false, true);
    try plan.access(3, testLocal(1), true, false);
    try plan.access(4, testLocal(2), true, false);
    for (plan.values.items) |*value| value.size = 1;
    try plan.solve();
    // The source pointer is dead, even though its bytes remain observable
    // through the alias. Pointer-slot reuse must not imply backing reuse.
    try std.testing.expectEqual(plan.values.items[0].slot, plan.values.items[2].slot);
    plan.values.items[1].representative = 0;
    try plan.extendAliasLifetimes(0);
    for (plan.values.items, 0..) |*value, i| {
        value.size = if (value.representative == i) 32 else 0;
    }
    plan.resetSlots();
    try plan.assignSlots();
    try std.testing.expectEqual(@as(usize, 2), plan.slots.items.len);
    try std.testing.expect(plan.values.items[0].slot != plan.values.items[2].slot);
    try std.testing.expectEqual(@as(?u32, null), plan.values.items[1].slotIndex());
}

test "stack plan uses linear interval storage for a wide straight-line block" {
    var plan = init(std.testing.allocator);
    defer plan.deinit();
    const count = 10000;
    for (0..count + 1) |_| _ = try plan.node();
    for (0..count) |i| {
        try plan.edge(@intCast(i), @intCast(i + 1));
        try plan.access(@intCast(i), testLocal(@intCast(i)), false, true);
        try plan.access(count, testLocal(@intCast(i)), true, false);
        plan.values.items[i].size = 8;
    }
    try plan.solve();
    try std.testing.expectEqual(@as(usize, count), plan.slots.items.len);
    for (plan.values.items) |v| try std.testing.expectEqual(@as(u32, 1), v.range_len);
}

fn checkLifetimeHoles(allocator: Allocator) (Allocator.Error || error{ TestExpectedEqual, TestUnexpectedResult })!void {
    var plan = init(allocator);
    defer plan.deinit();
    for (0..9) |_| _ = try plan.node();
    for (0..8) |i| try plan.edge(@intCast(i), @intCast(i + 1));
    // A occupies [0,2) and [6,8). B fits inside its hole. C starts in
    // the same hole but remains live during A's second occupied interval.
    try plan.access(0, testLocal(0), false, true);
    try plan.access(1, testLocal(0), true, false);
    try plan.access(6, testLocal(0), false, true);
    try plan.access(7, testLocal(0), true, false);
    try plan.access(2, testLocal(1), false, true);
    try plan.access(3, testLocal(1), true, false);
    try plan.access(4, testLocal(2), false, true);
    try plan.access(8, testLocal(2), true, false);
    for (plan.values.items) |*v| v.size = 8;
    try plan.solve();
    try std.testing.expectEqual(@as(usize, 2), plan.slots.items.len);
    try std.testing.expectEqual(plan.values.items[0].slot, plan.values.items[1].slot);
    try std.testing.expect(plan.values.items[0].slot != plan.values.items[2].slot);
}

test "stack plan reuses lifetime holes without overwriting future reservations" {
    try checkLifetimeHoles(std.testing.allocator);
}

test "stack plan releases all storage on allocation failure" {
    try std.testing.checkAllAllocationFailures(std.testing.allocator, checkLifetimeHoles, .{});
}

test "issue 12819 alias lifetimes preserve loop snapshots and extend owners through chains" {
    const gpa = std.testing.allocator;
    for ([_]bool{ false, true }) |read_previous| {
        var plan = Self.init(gpa);
        defer plan.deinit();
        const owner = testLocal(0);
        const alias = testLocal(1);
        const chained = testLocal(2);
        for (0..5) |_| _ = try plan.node();
        for (0..4) |i| try plan.edge(@intCast(i), @intCast(i + 1));
        try plan.edge(4, 0);
        try plan.access(0, owner, false, true);
        try plan.access(1, owner, true, false);
        try plan.access(1, alias, false, true);
        try plan.access(2, alias, true, false);
        try plan.access(2, chained, false, true);
        try plan.access(4, chained, true, false);
        // A guarded read of the previous iteration's value cannot use the
        // owner's refreshed bytes. No guard correlation is assumed here.
        if (read_previous) try plan.access(0, chained, true, false);
        plan.values.items[plan.localIndex(alias).?].representative = plan.localIndex(owner).?;
        plan.values.items[plan.localIndex(chained).?].representative = plan.localIndex(alias).?;
        try plan.solveAliasLifetimes(0);
        try std.testing.expectEqual(plan.localIndex(owner).?, plan.representative(plan.localIndex(alias).?));
        try std.testing.expectEqual(if (read_previous) plan.localIndex(chained).? else plan.localIndex(owner).?, plan.representative(plan.localIndex(chained).?));

        // Independently solve the accepted storage mapping. Coalescing the
        // original ranges must equal a fresh CFG solve of the aliased accesses.
        var reference = Self.init(gpa);
        defer reference.deinit();
        for (plan.nodes.items) |_| _ = try reference.node();
        for (plan.edges.items) |e| try reference.edge(e.from, e.to);
        for (plan.values.items) |v| _ = try reference.local(v.local);
        for (plan.accesses.items) |a| try reference.access(a.node, plan.values.items[a.value].local, a.read, a.write);
        for (reference.values.items, plan.values.items) |*v, solved| {
            v.representative = solved.representative;
            v.size = 8;
        }
        try reference.solveLifetimes();
        var expected_boundaries: std.ArrayList(Boundary) = .empty;
        defer expected_boundaries.deinit(gpa);
        var actual_boundaries: std.ArrayList(Boundary) = .empty;
        defer actual_boundaries.deinit(gpa);
        try reference.appendLifetimeBoundaries(0, &expected_boundaries);
        try plan.appendLifetimeBoundaries(0, &actual_boundaries);
        try std.testing.expectEqualSlices(Boundary, expected_boundaries.items, actual_boundaries.items);
        for (plan.values.items, 0..) |v, i| {
            try std.testing.expectEqualSlices(Range, reference.liveRanges(@intCast(i)), plan.liveRanges(@intCast(i)));
            if (v.representative == i) plan.values.items[i].size = 8 else plan.values.items[i].size = 0;
        }
        try plan.assignSlots();
        if (read_previous) try std.testing.expect(plan.values.items[0].slot != plan.values.items[2].slot);
    }
}

test "issue 12819 cyclic alias proposals retain independent storage" {
    var plan = Self.init(std.testing.allocator);
    defer plan.deinit();
    const first = try plan.node();
    const second = try plan.node();
    try plan.edge(first, second);
    try plan.edge(second, first);
    try plan.access(first, testLocal(0), true, false);
    try plan.access(first, testLocal(1), false, true);
    try plan.access(second, testLocal(1), true, false);
    try plan.access(second, testLocal(0), false, true);
    plan.values.items[0].representative = 1;
    plan.values.items[1].representative = 0;
    try plan.solveAliasLifetimes(first);
    try std.testing.expectEqual(@as(u32, 0), plan.representative(0));
    try std.testing.expectEqual(@as(u32, 1), plan.representative(1));
}

/// Lifetime probes `appendLifetimeBoundaries` makes for `value_count` values
/// that are each written by the first node of a straight-line chain of
/// `chain_len` statements and read by its last node.
fn straightLineBoundaryProbes(chain_len: u32, value_count: u32) (Allocator.Error || error{TestExpectedEqual})!u64 {
    var plan = init(std.testing.allocator);
    defer plan.deinit();
    for (0..chain_len + 1) |_| _ = try plan.node();
    for (0..chain_len) |i| try plan.edge(@intCast(i), @intCast(i + 1));
    for (0..value_count) |v| {
        try plan.access(0, testLocal(@intCast(v)), false, true);
        try plan.access(chain_len, testLocal(@intCast(v)), true, false);
    }
    for (plan.values.items) |*v| v.size = 8;
    try plan.solveLifetimes();
    var boundaries: std.ArrayList(Boundary) = .empty;
    defer boundaries.deinit(std.testing.allocator);
    const before = lifetime_probes.read();
    try plan.appendLifetimeBoundaries(0, &boundaries);
    const probes = lifetime_probes.read() - before;
    // Each value starts at the first node; the last node has no successor
    // at which to end it.
    try std.testing.expectEqual(@as(usize, value_count), boundaries.items.len);
    return probes;
}

// repro for https://github.com/roc-lang/roc/issues/13526
// Each value has one range, two accesses and no interior block exit, so
// finding its boundaries should cost the same however many statements its
// one range spans. Probing every statement inside the range makes the work
// grow linearly with the chain instead.
test "issue 13526 lifetime boundaries do not probe every statement of a live range" {
    if (@import("builtin").mode != .debug) return;
    const values = 16;
    const short = try straightLineBoundaryProbes(1000, values);
    const long = try straightLineBoundaryProbes(4000, values);
    if (long > short + short / 2) {
        std.debug.print(
            "lifetime boundary probes grew with chain length: {d} at 1000 statements, {d} at 4000\n",
            .{ short, long },
        );
    }
    try std.testing.expect(long <= short + short / 2);
}

fn boundaryLess(_: void, a: Boundary, b: Boundary) bool {
    if (a.value != b.value) return a.value < b.value;
    if (a.node != b.node) return a.node < b.node;
    return @backingInt(a.kind) < @backingInt(b.kind);
}

// The boundary scan visits only range ends, block exits and write-only
// accesses. It must find exactly the boundaries that checking every successor
// of every position inside every range finds.
test "lifetime boundaries match a scan of every position in every range" {
    var rng = std.Random.DefaultPrng.init(0x13526);
    const random = rng.random();
    for (0..300) |_| {
        var plan = init(std.testing.allocator);
        defer plan.deinit();
        const count = 24;
        const locals_count = 5;
        for (0..count) |_| _ = try plan.node();
        for (0..count) |i| {
            if (random.boolean()) try plan.access(@intCast(i), testLocal(random.uintLessThan(u32, locals_count)), true, false);
            if (random.boolean()) try plan.access(@intCast(i), testLocal(random.uintLessThan(u32, locals_count)), false, true);
        }
        var successors = @as([count]u32, @splat(0));
        for (0..count - 1) |i| {
            if (random.uintLessThan(u8, 8) != 0) {
                try plan.edge(@intCast(i), @intCast(i + 1));
                successors[i] |= @as(u32, 1) << @intCast(i + 1);
            }
            if (random.uintLessThan(u8, 4) == 0) {
                const next = 1 + random.uintLessThan(u32, count - 1);
                if (successors[i] & (@as(u32, 1) << @intCast(next)) == 0) {
                    try plan.edge(@intCast(i), next);
                    successors[i] |= @as(u32, 1) << @intCast(next);
                }
            }
        }
        for (plan.values.items) |*v| v.size = 8;
        try plan.solveLifetimes();

        var actual: std.ArrayList(Boundary) = .empty;
        defer actual.deinit(std.testing.allocator);
        try plan.appendLifetimeBoundaries(0, &actual);

        var expected: std.ArrayList(Boundary) = .empty;
        defer expected.deinit(std.testing.allocator);
        var position_nodes = @as([count]u32, @splat(0));
        for (plan.nodes.items, 0..) |n, i| position_nodes[n.position] = @intCast(i);
        const accesses = plan.sortedAccesses();
        var begin: usize = 0;
        while (begin < accesses.len) {
            const value = accesses[begin].value;
            var end = begin;
            while (end < accesses.len and accesses[end].value == value) : (end += 1) {}
            defer begin = end;
            const value_accesses = accesses[begin..end];
            if (plan.liveIn(value, value_accesses, 0)) continue;
            for (value_accesses) |value_access| {
                if (value_access.write and !plan.liveIn(value, value_accesses, value_access.node)) {
                    try expected.append(std.testing.allocator, .{ .node = value_access.node, .value = value, .kind = .start });
                }
            }
            for (plan.liveRanges(value)) |range| {
                for (range.start..range.end) |position| {
                    var it = plan.nodeSuccessors(position_nodes[position]);
                    while (it.next()) |successor| {
                        if (!plan.liveIn(value, value_accesses, successor)) {
                            try expected.append(std.testing.allocator, .{ .node = successor, .value = value, .kind = .end });
                        }
                    }
                }
            }
        }
        std.mem.sort(Boundary, actual.items, {}, boundaryLess);
        std.mem.sort(Boundary, expected.items, {}, boundaryLess);
        // A node's accesses to one value give at most one start there.
        expected.shrinkRetainingCapacity(dedupe(expected.items));
        actual.shrinkRetainingCapacity(dedupe(actual.items));
        try std.testing.expectEqualSlices(Boundary, expected.items, actual.items);
    }
}

fn dedupe(items: []Boundary) usize {
    var count: usize = 0;
    for (items) |item| {
        if (count > 0 and std.meta.eql(items[count - 1], item)) continue;
        items[count] = item;
        count += 1;
    }
    return count;
}
