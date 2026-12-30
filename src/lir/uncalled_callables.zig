//! Drops the bodies of function values no call can reach (design.md "Uncalled
//! Function Values").
//!
//! A `.boxy` function value is an erased callable holding its worker's
//! address, so following references keeps the worker of every function value
//! the program builds, called or not, with everything that worker reaches:
//! hosted functions, the host's own imports, and the runtime's helpers. This
//! pass asks which function values each erased call can call, and enters a
//! worker only when some entered procedure can call it.
//!
//! The analysis is an inclusion-based value flow over the whole program. Each
//! local that can hold a function value has a node, which collects the
//! *shapes* that can flow to it: a statement's record, tag, list or callable,
//! a constant, or part of a value the analysis does not track field by field.
//! A statement adds *uses* to the nodes it reads, and a use is applied to each
//! shape that reaches its node: a copy passes the shape on, a field read
//! passes on what the shape holds in that field, and a call enters the
//! callable's worker with the call's arguments. Procedures are walked when
//! they are entered, so an unentered body contributes nothing: a function
//! value called only from code nothing calls is uncalled itself.
//!
//! Everything the host receives, and everything it returns, is one value: the
//! host may call any function value it was ever given, with anything it was
//! ever given.
//!
//! Every packing and constant callable of an unentered worker then names one
//! shared worker whose body is `runtime_error`, and captures nothing. The
//! dynamic record gathered for a packing's captures goes with it, and
//! `ReachableProcs` removes the rest.
//!
//! It runs first, on LIR as `.boxy` lowering wrote it: before TRMC introduces
//! stores through addresses, and before any pass spends work on a body it
//! drops.

const std = @import("std");
const builtin = @import("builtin");
const base = @import("base");
const collections = @import("collections");
const core = @import("lir_core");
const layout_mod = @import("layout");
const BodyClone = @import("body_clone.zig");

const Allocator = std.mem.Allocator;
const GuardedList = collections.GuardedList;
const LIR = core.LIR;
const LirProgram = core.Program;
const LirStore = core.LirStore;
const LocalId = LIR.LocalId;
const ProcId = LIR.LirProcSpecId;
const StaticId = LIR.StaticDataId;
const ConstantId = LirProgram.StaticDataSymbolId;

/// Replace the function values of `result` that no call can reach.
pub fn run(result: *LirProgram.Result, frozen: *LirProgram.FrozenStaticData) Allocator.Error!void {
    if (result.const_roots.items.len != 0 or result.literal_roots.items.len != 0)
        uncalledInvariant("compile-time evaluation reads function values itself");
    var arena = std.heap.ArenaAllocator.init(result.store.allocator);
    defer arena.deinit();
    var solver = try Solver.init(arena.allocator(), result, frozen);
    try solver.solve();
    try rewrite(&solver);
}

fn uncalledInvariant(comptime message: []const u8) noreturn {
    base.invariant("{s}", .{"uncalled callables invariant violated: " ++ message});
}

/// One position a value can be in.
const NodeId = enum(u32) { _ };
const OptionalNode = collections.OptionalId(NodeId);

/// One shape a value can have.
const ShapeId = enum(u32) { _ };

const Shape = union(enum) {
    /// A record, tuple, argument block or payload of several values, one node
    /// per field in semantic order; a field that can hold no function value
    /// has none. A product of one field is that field's value everywhere,
    /// because an argument block of one argument is passed as the argument,
    /// and either side of an erased call may be the one that knows it.
    product: []const OptionalNode,
    /// A tag. Its discriminant is absent when a type table chooses it.
    tag: struct { discriminant: collections.OptionalU32, payload: OptionalNode },
    /// A list, whose items share one node.
    list: NodeId,
    /// A function value and the value its worker reads its captures from.
    callable: struct { proc: ProcId, capture: OptionalNode },
    /// The address of a type table, descriptor or plan: byte `offset` of a
    /// frozen constant.
    constant: Address,
    /// Any part of any value in this node, the values themselves included. A
    /// callable's captures are read by its worker alone and a constant's words
    /// by type table reads alone, so neither has parts.
    part: NodeId,
};

const Address = struct { constant: ConstantId, offset: u64 };

const Select = struct {
    /// Absent when a type table chooses the field.
    index: collections.OptionalU32,
    /// The product read may have one field, so its value may be the field
    /// itself (`Shape.product`).
    single: bool,
};

/// What is done with the values at a node.
const Use = union(enum) {
    /// A field of each value is read.
    field: Select,
    /// The payload of each value's tag is read: the whole payload, or one
    /// field of it.
    payload: struct { discriminant: collections.OptionalU32, field: ?Select },
    /// Every item of each value is read.
    item,
    /// This word of the type table at each address is read.
    word: u32,
    /// Each value is called.
    call,
    /// The runtime runs an operation each value, a descriptor, guides, calling
    /// the overrides it reaches.
    describe,
    /// `call`, for every part of each value.
    call_parts,
    /// `word`, for every part of each value.
    word_parts: u32,
    /// `describe`, for every part of each value.
    describe_parts,
};

/// A use of a node's values, which every such use of the node shares: each of
/// them meets each value, so meeting at one pair of nodes loses nothing, and
/// costs each use and each value one edge instead of one for each pair.
const SharedUse = struct {
    use: Use,
    /// Everything read, everything the calls return, or everything the
    /// descriptors describe.
    at: NodeId,
    /// The argument blocks of the calls.
    args: OptionalNode,
};

const Node = struct {
    shapes: std.ArrayList(ShapeId) = .empty,
    /// A bit for each shape, set for those in `shapes`, once there are more of
    /// those than `few_shapes`.
    members: []u64 = &.{},
    /// Something is done with this node's values, so they are gathered here.
    /// Until then, `sources` says where they are.
    wanted: bool = false,
    /// Until this node is wanted, the nodes whose values are here too.
    sources: std.ArrayList(NodeId) = .empty,
    /// The wanted nodes this node's values are passed on to.
    copies: std.ArrayList(NodeId) = .empty,
    uses: std.ArrayList(SharedUse) = .empty,
    /// How many of `shapes` every copy and use has been applied to, or is
    /// about to be (`Solver.to_apply`).
    applied: u32 = 0,
    /// The one `part` shape naming this node.
    part: ?ShapeId = null,

    /// How many shapes are looked through one by one.
    const few_shapes = 8;

    fn holds(self: *const Node, shape: ShapeId) bool {
        const bit = @backingInt(shape);
        if (self.shapes.items.len <= few_shapes) return std.mem.findScalar(ShapeId, self.shapes.items, shape) != null;
        return bit / 64 < self.members.len and self.members[bit / 64] >> @intCast(bit % 64) & 1 != 0;
    }

    /// Hold `shape`, which this node does not. `shape_count` is how many
    /// shapes there are.
    fn add(self: *Node, arena: Allocator, shape: ShapeId, shape_count: usize) Allocator.Error!void {
        const count = self.shapes.items.len;
        if (count >= few_shapes) try self.countMembers(arena, shape_count);
        try self.shapes.append(arena, shape);
        if (count >= few_shapes) self.members[@backingInt(shape) / 64] |= @as(u64, 1) << @intCast(@backingInt(shape) % 64);
    }

    /// Hold everything `from`, which has `members`, holds.
    fn addAll(self: *Node, arena: Allocator, from: *const Node, shape_count: usize) Allocator.Error!void {
        try self.countMembers(arena, shape_count);
        // Either may have room for shapes there are not yet.
        const words = @min(from.members.len, self.members.len);
        for (from.members[0..words], 0..) |word, index| {
            var added = word & ~self.members[index];
            self.members[index] |= added;
            while (added != 0) : (added &= added - 1) {
                try self.shapes.append(arena, @fromBackingInt(@intCast(index * 64 + @ctz(added))));
            }
        }
    }

    /// Give `members` a bit for each of `shape_count` shapes.
    fn countMembers(self: *Node, arena: Allocator, shape_count: usize) Allocator.Error!void {
        const needed = shape_count / 64 + 1;
        if (self.members.len >= needed) {
            if (self.shapes.items.len > few_shapes) return;
        } else {
            const members = try arena.alloc(u64, needed + needed / 2);
            @memcpy(members[0..self.members.len], self.members);
            @memset(members[self.members.len..], 0);
            arena.free(self.members);
            self.members = members;
        }
        if (self.shapes.items.len <= few_shapes) for (self.shapes.items) |held| {
            self.members[@backingInt(held) / 64] |= @as(u64, 1) << @intCast(@backingInt(held) % 64);
        };
    }
};

const Edge = struct { from: NodeId, to: NodeId };

/// A statement building a function value of `worker`.
const Packing = struct {
    owner: ProcId,
    stmt: LIR.CFStmtId,
    target: LocalId,
    next: LIR.CFStmtId,
    worker: ProcId,
    /// The dynamic capture record `stmt` consumes, when the statement before
    /// `stmt` builds it.
    record: ?struct { stmt: LIR.CFStmtId, local: LocalId } = null,
};

const Solver = struct {
    arena: Allocator,
    result: *LirProgram.Result,
    store: *LirStore,
    layouts: *const layout_mod.Store,
    frozen: *LirProgram.FrozenStaticData,

    nodes: std.ArrayList(Node) = .empty,
    /// The node each node was merged into (`collapse`), or itself.
    leaders: std.ArrayList(NodeId) = .empty,
    shapes: std.ArrayList(Shape) = .empty,
    copies: std.AutoHashMapUnmanaged(Edge, void) = .empty,
    /// Where each use is in its node's `uses`.
    use_at: std.AutoHashMapUnmanaged(struct { node: NodeId, use: Use }, u32) = .empty,
    /// Nodes holding shapes no copy or use has been applied to.
    pending: std.ArrayList(NodeId) = .empty,
    /// Copies and uses to apply to the first `shapes` shapes of their nodes,
    /// which were applied before the copy or use was added.
    to_apply: std.ArrayList(struct { node: NodeId, added: union(enum) { copy: NodeId, use: u32 }, shapes: u32 }) = .empty,
    /// How many shapes copies passed on since the last `collapse`.
    passed_on: usize = 0,
    /// Nodes `want` is yet to ask the sources of.
    to_want: std.ArrayList(NodeId) = .empty,
    /// Nodes `collapse` found to hold the same values.
    to_merge: std.ArrayList(Edge) = .empty,

    local_nodes: collections.OptionalIndexColumn(NodeId),
    result_nodes: collections.OptionalIndexColumn(NodeId),
    slot_nodes: collections.OptionalIndexColumn(NodeId),
    /// Whether a value of each layout can hold a function value.
    holding: std.DynamicBitSetUnmanaged = .{},
    /// The shape at each address of a frozen constant that a relocation names.
    address_shapes: std.AutoHashMapUnmanaged(Address, ShapeId) = .empty,
    /// The relocation at each address of the constants in `indexed`.
    relocation_at: std.AutoHashMapUnmanaged(Address, u32) = .empty,
    indexed: std.DynamicBitSetUnmanaged,
    /// The node of the values each constant descriptor describes.
    described: collections.OptionalIndexColumn(NodeId),
    /// The node of every value each constant names, as far as its pointers
    /// lead.
    images: collections.OptionalIndexColumn(NodeId),
    /// The export of each static data slot frozen data defines.
    slot_exports: collections.OptionalIndexColumn(ConstantId),

    /// Pointers in constants whose values `image` is yet to hold, constant
    /// descriptors whose own pointers are yet to be followed, and static data
    /// slots whose nodes are yet to be filled: constants nest as deeply as the
    /// program writes them.
    to_image: std.ArrayList(struct { image: NodeId, relocation: LirProgram.StaticDataRelocation }) = .empty,
    to_describe: std.ArrayList(ConstantId) = .empty,
    to_fill: std.ArrayList(StaticId) = .empty,

    entered: std.DynamicBitSetUnmanaged,
    /// Every function value the entered procedures build, by procedure.
    packings: std.ArrayList(Packing) = .empty,
    to_walk: std.ArrayList(ProcId) = .empty,
    visited: std.DynamicBitSetUnmanaged,
    walk: std.ArrayList(LIR.CFStmtId) = .empty,
    /// Everything the host holds.
    host: NodeId = undefined,
    host_part: ShapeId = undefined,

    fn init(arena: Allocator, result: *LirProgram.Result, frozen: *LirProgram.FrozenStaticData) Allocator.Error!Solver {
        const store = &result.store;
        const slots = result.static_data_values.items.len;
        var self: Solver = .{
            .arena = arena,
            .result = result,
            .store = store,
            .layouts = &result.layouts,
            .frozen = frozen,
            .local_nodes = try .initFilled(arena, store.localCount()),
            .result_nodes = try .initFilled(arena, store.procSpecCount()),
            .slot_nodes = try .initFilled(arena, slots),
            .slot_exports = try .initFilled(arena, slots),
            .indexed = try .initEmpty(arena, frozen.exports.len),
            .described = try .initFilled(arena, frozen.exports.len),
            .images = try .initFilled(arena, frozen.exports.len),
            .entered = try .initEmpty(arena, store.procSpecCount()),
            .visited = try .initEmpty(arena, store.cfStmtCount()),
        };
        try self.findHoldingLayouts();
        for (frozen.exports, 0..) |item, index| {
            if (item.value_id) |id| self.slot_exports.set(@backingInt(id), @fromBackingInt(@intCast(index)));
        }
        self.host = try self.addNode();
        self.host_part = try self.partShape(self.host);
        const held_by_host = try self.nodeOf(self.host_part);
        try self.callValues(held_by_host, held_by_host, self.host);
        return self;
    }

    fn solve(self: *Solver) Allocator.Error!void {
        for (self.result.root_procs.items) |proc| try self.enterFromHost(proc);
        for (self.result.exported_procs.items) |proc| try self.enterFromHost(proc);
        for (self.result.requested_layouts.items) |request| {
            if (request.initializer.get()) |initializer| try self.enterFromHost(initializer);
        }
        for (self.frozen.exports, 0..) |item, index| {
            if (!item.is_exported) continue;
            try self.addCopy(try self.nodeOf(try self.addressShape(.{ .constant = @fromBackingInt(@intCast(index)), .offset = item.symbol_offset })), self.host);
        }
        while (true) {
            if (self.to_apply.pop()) |entry| {
                // A merged node's copies and uses were queued for its leader.
                if (self.find(entry.node) != entry.node) continue;
                switch (entry.added) {
                    .copy => |to| try self.passOn(entry.node, to, 0, entry.shapes),
                    .use => |use| try self.applyUse(entry.node, use, 0, entry.shapes),
                }
            } else if (self.passed_on / 8 > self.nodes.items.len + self.copies.count()) {
                try self.collapse();
            } else if (self.pending.pop()) |node| {
                if (self.find(node) == node) try self.settle(node);
            } else if (self.to_image.pop()) |captured| {
                try self.holdImage(captured.image, captured.relocation);
            } else if (self.to_describe.pop()) |constant| {
                try self.describeNested(constant);
            } else if (self.to_fill.pop()) |slot| {
                try self.fillSlot(slot);
            } else if (self.to_walk.pop()) |proc| {
                try self.walkProc(proc);
            } else break;
        }
    }

    // -- Nodes, shapes and uses --

    fn addNode(self: *Solver) Allocator.Error!NodeId {
        const id: NodeId = @fromBackingInt(@intCast(self.nodes.items.len));
        try self.nodes.append(self.arena, .{});
        try self.leaders.append(self.arena, id);
        return id;
    }

    /// The node `node` was merged into, or itself.
    fn find(self: *Solver, node: NodeId) NodeId {
        const leaders = self.leaders.items;
        var at = node;
        while (leaders[@backingInt(at)] != at) {
            leaders[@backingInt(at)] = leaders[@backingInt(leaders[@backingInt(at)])];
            at = leaders[@backingInt(at)];
        }
        return at;
    }

    fn nodeOf(self: *Solver, shape: ShapeId) Allocator.Error!NodeId {
        const node = try self.addNode();
        try self.hold(node, shape);
        return node;
    }

    fn addShape(self: *Solver, shape: Shape) Allocator.Error!ShapeId {
        const id: ShapeId = @fromBackingInt(@intCast(self.shapes.items.len));
        try self.shapes.append(self.arena, shape);
        return id;
    }

    fn hold(self: *Solver, to: NodeId, shape: ShapeId) Allocator.Error!void {
        const node = self.find(to);
        const entry = &self.nodes.items[@backingInt(node)];
        if (entry.holds(shape)) return;
        if (entry.applied == entry.shapes.items.len) try self.pending.append(self.arena, node);
        try entry.add(self.arena, shape, self.shapes.items.len);
    }

    /// Everything at `source` is also at `target`.
    fn addCopy(self: *Solver, source: NodeId, target: NodeId) Allocator.Error!void {
        const from = self.find(source);
        const to = self.find(target);
        if (from == to) return;
        if ((try self.copies.getOrPut(self.arena, .{ .from = from, .to = to })).found_existing) return;
        const entry = &self.nodes.items[@backingInt(to)];
        if (!entry.wanted) return entry.sources.append(self.arena, from);
        try self.want(from);
        try self.passTo(from, to);
    }

    /// `from` passes what it holds, and everything it comes to hold, on to
    /// `to`.
    fn passTo(self: *Solver, from: NodeId, to: NodeId) Allocator.Error!void {
        const entry = &self.nodes.items[@backingInt(from)];
        try entry.copies.append(self.arena, to);
        if (entry.applied > 0) try self.to_apply.append(self.arena, .{ .node = from, .added = .{ .copy = to }, .shapes = entry.applied });
    }

    /// Gather the values of `node`, and of every node they come from.
    fn want(self: *Solver, node: NodeId) Allocator.Error!void {
        if (self.nodes.items[@backingInt(node)].wanted) return;
        self.nodes.items[@backingInt(node)].wanted = true;
        try self.to_want.append(self.arena, node);
        while (self.to_want.pop()) |to| {
            const sources = self.nodes.items[@backingInt(to)].sources;
            self.nodes.items[@backingInt(to)].sources = .empty;
            for (sources.items) |source| {
                const from = self.find(source);
                if (from == to) continue;
                try self.passTo(from, to);
                const entry = &self.nodes.items[@backingInt(from)];
                if (entry.wanted) continue;
                entry.wanted = true;
                try self.to_want.append(self.arena, from);
            }
        }
    }

    /// Use the values at `source` as `use` says.
    fn useValues(self: *Solver, source: NodeId, use: Use) Allocator.Error!SharedUse {
        const node = self.find(source);
        try self.want(node);
        const found = try self.use_at.getOrPut(self.arena, .{ .node = node, .use = use });
        if (found.found_existing) return self.nodes.items[@backingInt(node)].uses.items[found.value_ptr.*];
        const shared: SharedUse = .{
            .use = use,
            .at = try self.addNode(),
            .args = if (use == .call or use == .call_parts) .some(try self.addNode()) else .none,
        };
        const entry = &self.nodes.items[@backingInt(node)];
        const index: u32 = @intCast(entry.uses.items.len);
        found.value_ptr.* = index;
        try entry.uses.append(self.arena, shared);
        if (entry.applied > 0) try self.to_apply.append(self.arena, .{ .node = node, .added = .{ .use = index }, .shapes = entry.applied });
        // The field of a one-field product is the product.
        if (use == .field and use.field.single) try self.addCopy(node, shared.at);
        return shared;
    }

    /// What reading the values at `source` as `use` says gives is at `to`.
    fn readValues(self: *Solver, source: NodeId, use: Use, to: NodeId) Allocator.Error!void {
        try self.addCopy((try self.useValues(source, use)).at, to);
    }

    /// The values at `callee` are called with the argument blocks at `args`,
    /// and what they return is at `result`.
    fn callValues(self: *Solver, callee: NodeId, args: ?NodeId, result: ?NodeId) Allocator.Error!void {
        const call = try self.useValues(callee, .call);
        if (args) |from| try self.addCopy(from, call.args.get().?);
        if (result) |to| try self.addCopy(call.at, to);
    }

    /// The shape standing for any part of the values at `node`.
    fn partShape(self: *Solver, of: NodeId) Allocator.Error!ShapeId {
        const node = self.find(of);
        if (self.nodes.items[@backingInt(node)].part) |existing| return existing;
        const shape = try self.addShape(.{ .part = node });
        self.nodes.items[@backingInt(node)].part = shape;
        return shape;
    }

    /// Apply every copy and use of `node` to the shapes that reached it since
    /// it last settled. A copy or use added meanwhile is applied to them later
    /// (`to_apply`).
    fn settle(self: *Solver, node: NodeId) Allocator.Error!void {
        const index = @backingInt(node);
        while (true) {
            const entry = &self.nodes.items[index];
            const start = entry.applied;
            const end: u32 = @intCast(entry.shapes.items.len);
            if (start == end) return;
            entry.applied = end;
            const copy_count = entry.copies.items.len;
            const use_count = entry.uses.items.len;
            for (0..copy_count) |at| try self.passOn(node, self.nodes.items[index].copies.items[at], start, end);
            for (0..use_count) |at| try self.applyUse(node, at, start, end);
        }
    }

    /// `target` holds the shapes `start..end` of `node`.
    fn passOn(self: *Solver, node: NodeId, target: NodeId, start: u32, end: u32) Allocator.Error!void {
        const to = self.find(target);
        if (to == node) return;
        const from = &self.nodes.items[@backingInt(node)];
        if (end - start > from.members.len and from.shapes.items.len > Node.few_shapes) {
            // Looking at every shape there is, a word of them at a time, is
            // less work. `to` holds the ones outside `start..end` already, or
            // is about to.
            self.passed_on += from.members.len;
            const entry = &self.nodes.items[@backingInt(to)];
            const settled = entry.applied == entry.shapes.items.len;
            try entry.addAll(self.arena, from, self.shapes.items.len);
            if (settled and entry.applied != entry.shapes.items.len) try self.pending.append(self.arena, to);
            return;
        }
        self.passed_on += end - start;
        for (start..end) |index| try self.hold(to, self.nodes.items[@backingInt(node)].shapes.items[index]);
    }

    /// Apply a use of `node` to its shapes `start..end`.
    fn applyUse(self: *Solver, node: NodeId, use_index: usize, start: u32, end: u32) Allocator.Error!void {
        const shared = self.nodes.items[@backingInt(node)].uses.items[use_index];
        for (start..end) |index| try self.apply(shared, self.nodes.items[@backingInt(node)].shapes.items[index]);
    }

    fn apply(self: *Solver, shared: SharedUse, shape_id: ShapeId) Allocator.Error!void {
        const shape = self.shapes.items[@backingInt(shape_id)];
        const at = shared.at;
        switch (shared.use) {
            .field => |select| switch (shape) {
                .product => |fields| if (select.index.get()) |index| {
                    if (index < fields.len) {
                        if (fields[index].get()) |field| try self.addCopy(field, at);
                    }
                } else for (fields) |field| {
                    if (field.get()) |part| try self.addCopy(part, at);
                },
                .part => try self.hold(at, shape_id),
                .tag, .list, .callable, .constant => {},
            },
            .payload => |read| switch (shape) {
                .tag => |tag| {
                    const payload = tag.payload.get() orelse return;
                    if (tag.discriminant.get()) |made| {
                        if (read.discriminant.get()) |wanted| if (made != wanted) return;
                    }
                    if (read.field) |select| {
                        try self.readValues(payload, .{ .field = select }, at);
                    } else try self.addCopy(payload, at);
                },
                .part => try self.hold(at, shape_id),
                .product, .list, .callable, .constant => {},
            },
            .item => switch (shape) {
                .list => |items| try self.addCopy(items, at),
                .part => try self.hold(at, shape_id),
                .product, .tag, .callable, .constant => {},
            },
            .word => |index| switch (shape) {
                .constant => |address| try self.holdWord(address, index, at),
                .part => |held| try self.readValues(held, .{ .word_parts = index }, at),
                .product, .tag, .list, .callable => {},
            },
            .call => switch (shape) {
                .callable => |callable| try self.enterCallable(callable.proc, callable.capture.get(), shared.args.get(), at),
                .part => |held| try self.usePart(shared, .call_parts, held),
                .product, .tag, .list, .constant => {},
            },
            .describe => switch (shape) {
                .constant => |address| try self.addCopy(at, try self.describedNode(address.constant)),
                .part => |held| try self.usePart(shared, .describe_parts, held),
                .product, .tag, .list, .callable => {},
            },
            .call_parts, .word_parts, .describe_parts => switch (shape) {
                .product => |fields| for (fields) |field| {
                    if (field.get()) |part| try self.usePart(shared, shared.use, part);
                },
                .tag => |tag| if (tag.payload.get()) |payload| try self.usePart(shared, shared.use, payload),
                .list => |items| try self.usePart(shared, shared.use, items),
                .part => |held| try self.usePart(shared, shared.use, held),
                .callable => |callable| if (shared.use == .call_parts) try self.enterCallable(callable.proc, callable.capture.get(), shared.args.get(), at),
                .constant => |address| if (shared.use == .word_parts) {
                    try self.holdWord(address, shared.use.word_parts, at);
                } else if (shared.use == .describe_parts) try self.addCopy(at, try self.describedNode(address.constant)),
            },
        }
    }

    /// The use `shared` of a value is the use `use` of the values at `part`.
    fn usePart(self: *Solver, shared: SharedUse, use: Use, part: NodeId) Allocator.Error!void {
        const inner = try self.useValues(part, use);
        if (use == .describe_parts) return self.addCopy(shared.at, inner.at);
        try self.addCopy(inner.at, shared.at);
        if (shared.args.get()) |args| try self.addCopy(args, inner.args.get().?);
    }

    // -- Merging --

    /// Merge the nodes of every cycle of copies. They hold the same values,
    /// and passing each value around the cycle would cost more than everything
    /// else here: whatever the host or an unknown function value can pass
    /// around reaches all of them. It runs whenever copies have passed on eight
    /// shapes for each node and copy there is to look at, which takes about as
    /// long as looking at them, so it never costs much more than they do.
    fn collapse(self: *Solver) Allocator.Error!void {
        self.passed_on = 0;
        const count = self.nodes.items.len;
        // Tarjan's algorithm, with its stack of calls in `path`.
        const order = try self.arena.alloc(u32, count);
        defer self.arena.free(order);
        @memset(order, 0);
        const low = try self.arena.alloc(u32, count);
        defer self.arena.free(low);
        var open: std.DynamicBitSetUnmanaged = try .initEmpty(self.arena, count);
        defer open.deinit(self.arena);
        const Step = struct { node: NodeId, next: u32 };
        var path: std.ArrayList(Step) = .empty;
        defer path.deinit(self.arena);
        var stack: std.ArrayList(NodeId) = .empty;
        defer stack.deinit(self.arena);
        var reached: u32 = 0;
        for (0..count) |first| {
            if (order[first] != 0 or self.leaders.items[first] != @as(NodeId, @fromBackingInt(@intCast(first)))) continue;
            try path.append(self.arena, .{ .node = @fromBackingInt(@intCast(first)), .next = 0 });
            while (path.items.len > 0) {
                const step = &path.items[path.items.len - 1];
                const node = @backingInt(step.node);
                if (step.next == 0) {
                    reached += 1;
                    order[node] = reached;
                    low[node] = reached;
                    open.set(node);
                    try stack.append(self.arena, step.node);
                }
                const copies = self.nodes.items[node].copies.items;
                if (step.next < copies.len) {
                    const to = self.find(copies[step.next]);
                    step.next += 1;
                    if (order[@backingInt(to)] == 0) {
                        try path.append(self.arena, .{ .node = to, .next = 0 });
                    } else if (open.isSet(@backingInt(to))) low[node] = @min(low[node], order[@backingInt(to)]);
                    continue;
                }
                const done = step.node;
                _ = path.pop();
                if (path.items.len > 0) {
                    const parent = @backingInt(path.items[path.items.len - 1].node);
                    low[parent] = @min(low[parent], low[node]);
                }
                if (low[node] != order[node]) continue;
                while (true) {
                    const member = stack.pop().?;
                    open.unset(@backingInt(member));
                    if (member == done) break;
                    try self.to_merge.append(self.arena, .{ .from = member, .to = done });
                }
            }
        }
        if (self.to_merge.items.len == 0) return;
        while (self.to_merge.pop()) |same| try self.merge(same.from, same.to);
        // Copies between merged nodes name their leaders from here on.
        self.copies.clearRetainingCapacity();
        for (self.nodes.items, 0..) |*entry, index| {
            const from: NodeId = @fromBackingInt(@intCast(index));
            if (self.leaders.items[index] != from) continue;
            if (!entry.wanted) {
                var count_kept: usize = 0;
                for (entry.sources.items) |source| {
                    const origin = self.find(source);
                    if (origin == from) continue;
                    if ((try self.copies.getOrPut(self.arena, .{ .from = origin, .to = from })).found_existing) continue;
                    entry.sources.items[count_kept] = origin;
                    count_kept += 1;
                }
                entry.sources.shrinkRetainingCapacity(count_kept);
            }
            var kept: usize = 0;
            for (entry.copies.items) |target| {
                const to = self.find(target);
                if (to == from) continue;
                if ((try self.copies.getOrPut(self.arena, .{ .from = from, .to = to })).found_existing) continue;
                entry.copies.items[kept] = to;
                kept += 1;
            }
            entry.copies.shrinkRetainingCapacity(kept);
        }
    }

    /// `first` and `second` hold the same values, so one of them stands for
    /// both, and so do the nodes their shared uses meet at.
    fn merge(self: *Solver, first: NodeId, second: NodeId) Allocator.Error!void {
        const a = self.find(first);
        const b = self.find(second);
        if (a == b) return;
        if (self.nodes.items[@backingInt(a)].wanted) try self.want(b);
        if (self.nodes.items[@backingInt(b)].wanted) try self.want(a);
        const a_entry = self.nodes.items[@backingInt(a)];
        const b_entry = self.nodes.items[@backingInt(b)];
        const a_larger = a_entry.copies.items.len + a_entry.uses.items.len >= b_entry.copies.items.len + b_entry.uses.items.len;
        const leader = if (a_larger) a else b;
        const merged = if (a_larger) b else a;
        const from = if (a_larger) b_entry else a_entry;
        self.leaders.items[@backingInt(merged)] = leader;
        self.nodes.items[@backingInt(merged)] = .{};
        const into = &self.nodes.items[@backingInt(leader)];
        if (into.part == null) into.part = from.part;
        try into.sources.appendSlice(self.arena, from.sources.items);
        for (from.copies.items) |to| {
            if ((try self.copies.getOrPut(self.arena, .{ .from = leader, .to = to })).found_existing) continue;
            try into.copies.append(self.arena, to);
            if (into.applied > 0) try self.to_apply.append(self.arena, .{ .node = leader, .added = .{ .copy = to }, .shapes = into.applied });
        }
        for (from.uses.items) |shared| {
            _ = self.use_at.remove(.{ .node = merged, .use = shared.use });
            const found = try self.use_at.getOrPut(self.arena, .{ .node = leader, .use = shared.use });
            if (found.found_existing) {
                const existing = into.uses.items[found.value_ptr.*];
                try self.to_merge.append(self.arena, .{ .from = shared.at, .to = existing.at });
                if (shared.args.get()) |args| try self.to_merge.append(self.arena, .{ .from = args, .to = existing.args.get().? });
                continue;
            }
            const index: u32 = @intCast(into.uses.items.len);
            found.value_ptr.* = index;
            try into.uses.append(self.arena, shared);
            if (into.applied > 0) try self.to_apply.append(self.arena, .{ .node = leader, .added = .{ .use = index }, .shapes = into.applied });
        }
        for (from.shapes.items) |shape| try self.hold(leader, shape);
    }

    // -- Constants --

    fn pointerSize(self: *const Solver) u32 {
        return self.layouts.targetUsize().size();
    }

    fn constantExport(self: *const Solver, id: ConstantId) *const LirProgram.StaticDataExport {
        return &self.frozen.exports[@backingInt(id)];
    }

    fn holdTarget(self: *Solver, to: NodeId, relocation: LirProgram.StaticDataRelocation) Allocator.Error!void {
        try self.hold(to, try self.targetShape(relocation) orelse return);
    }

    /// The shape of the value `relocation` points at.
    fn targetShape(self: *Solver, relocation: LirProgram.StaticDataRelocation) Allocator.Error!?ShapeId {
        const constant = switch (relocation.target) {
            .data_symbol => |id| id,
            .named => return null,
        };
        const base_offset = self.constantExport(constant).symbol_offset;
        const offset: u64 = @intCast(@as(i64, base_offset) + relocation.addend);
        return try self.addressShape(.{ .constant = constant, .offset = offset });
    }

    /// Word `index` of the type table at `address` is at `to`.
    fn holdWord(self: *Solver, address: Address, index: u32, to: NodeId) Allocator.Error!void {
        const offset = address.offset + LIR.tableEntryOffset(index, self.pointerSize());
        if (try self.relocationAt(.{ .constant = address.constant, .offset = offset })) |relocation| try self.holdTarget(to, relocation);
    }

    /// The pointer stored at `address`, or null when the word there is none.
    fn relocationAt(self: *Solver, address: Address) Allocator.Error!?LirProgram.StaticDataRelocation {
        const relocations = self.constantExport(address.constant).relocations;
        if (!self.indexed.isSet(@backingInt(address.constant))) {
            self.indexed.set(@backingInt(address.constant));
            for (relocations, 0..) |relocation, index| {
                try self.relocation_at.put(self.arena, .{ .constant = address.constant, .offset = relocation.offset }, @intCast(index));
            }
        }
        return relocations[self.relocation_at.get(address) orelse return null];
    }

    /// The shape of the value whose representation is `address`: the callable
    /// whose function pointer is there, or the address itself.
    fn addressShape(self: *Solver, address: Address) Allocator.Error!ShapeId {
        if (self.address_shapes.get(address)) |existing| return existing;
        const pointer = try self.relocationAt(address);
        const proc = (if (pointer) |relocation| relocation.procedure.get() else null) orelse {
            const shape = try self.addShape(.{ .constant = address });
            try self.address_shapes.put(self.arena, address, shape);
            return shape;
        };
        const capture_offset = pointer.?.callable_capture_offset.get() orelse
            uncalledInvariant("a constant callable names no capture offset");
        // The bytes do not say which capture each word is of. A callable can
        // capture itself, so its shape is recorded before its captures are
        // read.
        const captures = try self.addNode();
        const capture = try self.nodeOf(try self.partShape(captures));
        const shape = try self.addShape(.{ .callable = .{ .proc = proc, .capture = .some(capture) } });
        try self.address_shapes.put(self.arena, address, shape);
        for (self.constantExport(address.constant).relocations) |captured| {
            if (captured.offset >= address.offset + capture_offset) try self.to_image.append(self.arena, .{ .image = captures, .relocation = captured });
        }
        return shape;
    }

    /// `image` holds the value `relocation` points at, and every value that one
    /// names.
    fn holdImage(self: *Solver, image: NodeId, relocation: LirProgram.StaticDataRelocation) Allocator.Error!void {
        const target = try self.targetShape(relocation) orelse return;
        try self.hold(image, target);
        const shape = self.shapes.items[@backingInt(target)];
        if (shape == .constant) try self.addCopy(try self.imageNode(shape.constant.constant), image);
    }

    /// The node of every value `constant` names, as far as its pointers lead.
    fn imageNode(self: *Solver, constant: ConstantId) Allocator.Error!NodeId {
        const index = @backingInt(constant);
        if (self.images.get(index)) |existing| return existing;
        const image = try self.addNode();
        self.images.set(index, image);
        for (self.constantExport(constant).relocations) |relocation| try self.to_image.append(self.arena, .{ .image = image, .relocation = relocation });
        return image;
    }

    /// The node of the values the runtime walks `constant`, a descriptor, over.
    fn describedNode(self: *Solver, constant: ConstantId) Allocator.Error!NodeId {
        const index = @backingInt(constant);
        if (self.described.get(index)) |existing| return existing;
        const described = try self.addNode();
        self.described.set(index, described);
        try self.to_describe.append(self.arena, constant);
        return described;
    }

    /// The runtime calls the overrides `constant` names on parts of the values
    /// it describes, and walks the descriptors it names over those parts.
    fn describeNested(self: *Solver, constant: ConstantId) Allocator.Error!void {
        const described = self.described.get(@backingInt(constant)).?;
        const args = try self.nodeOf(try self.partShape(described));
        for (self.constantExport(constant).relocations) |relocation| {
            const target = try self.targetShape(relocation) orelse continue;
            switch (self.shapes.items[@backingInt(target)]) {
                .callable => |callable| try self.enterCallable(callable.proc, callable.capture.get(), args, null),
                .constant => |nested| try self.addCopy(described, try self.describedNode(nested.constant)),
                .product, .tag, .list, .part => uncalledInvariant("a pointer in a constant points at a value"),
            }
        }
    }

    /// The node of the value static data slot `id` holds.
    fn slotNode(self: *Solver, id: StaticId) Allocator.Error!NodeId {
        const index = @backingInt(id);
        if (self.slot_nodes.get(index)) |existing| return existing;
        const node = try self.addNode();
        self.slot_nodes.set(index, node);
        try self.to_fill.append(self.arena, id);
        return node;
    }

    fn fillSlot(self: *Solver, id: StaticId) Allocator.Error!void {
        const index = @backingInt(id);
        const node = self.slot_nodes.get(index).?;
        const value = self.result.static_data_values.items[index];
        if (self.slot_exports.get(index)) |constant| {
            const item = self.constantExport(constant);
            const tag = self.layouts.getLayout(value.layout_idx).tag;
            if (tag == .erased_callable or tag == .scalar) {
                // The slot's bytes are one pointer, the value itself.
                if (try self.relocationAt(.{ .constant = constant, .offset = item.symbol_offset })) |relocation| try self.holdTarget(node, relocation);
            } else {
                const image = try self.addNode();
                for (item.relocations) |relocation| try self.holdImage(image, relocation);
                try self.hold(node, try self.partShape(image));
            }
        } else if (value.initializer.get()) |initializer| {
            try self.enter(initializer);
            if (try self.resultNode(initializer)) |made| try self.addCopy(made, node);
        } else if (value.parts) |parts| {
            const children = parts.children;
            switch (parts.kind) {
                .word => {},
                .product => try self.holdProduct(node, @as([]const StaticId, children)),
                .box => try self.addCopy(try self.slotNode(children[0]), node),
                .list => try self.holdList(node, @as([]const StaticId, children)),
                .tag => |discriminant| {
                    const payload = try self.addNode();
                    try self.holdProduct(payload, @as([]const StaticId, children));
                    try self.hold(node, try self.addShape(.{ .tag = .{ .discriminant = .some(discriminant), .payload = .some(payload) } }));
                },
                .callable => |callable| try self.hold(node, try self.addShape(.{ .callable = .{
                    .proc = callable.proc,
                    .capture = if (children.len == 0) .none else .some(try self.slotNode(children[0])),
                } })),
            }
        } else if (value.callable.get()) |proc| {
            try self.hold(node, try self.addShape(.{ .callable = .{ .proc = proc, .capture = .none } }));
        } else if (value.representation_of) |source| {
            try self.addCopy(try self.slotNode(source.slot), node);
        } else if (value.stored == null) {
            uncalledInvariant("a static data slot has no producer");
        }
    }

    // -- Values --

    /// Which layouts' values can hold a function value: the ones that are
    /// function values, addresses or dynamic values, and every layout with
    /// such a part. Layouts contain each other, so the answer spreads from
    /// parts to the layouts they are parts of.
    fn findHoldingLayouts(self: *Solver) Allocator.Error!void {
        const count = self.layouts.layoutCount();
        self.holding = try .initEmpty(self.arena, count);
        // The layouts each layout is a part of, as chains of `parents`.
        const Parent = struct { layout: layout_mod.Idx, next: collections.OptionalU32 };
        var parents: std.ArrayList(Parent) = .empty;
        const first_parent = try self.arena.alloc(collections.OptionalU32, count);
        @memset(first_parent, .none);
        var found: std.ArrayList(layout_mod.Idx) = .empty;
        for (0..count) |index| {
            const idx: layout_mod.Idx = @fromBackingInt(@intCast(index));
            const value = self.layouts.getLayout(idx);
            const parts: Parts = switch (value.tag) {
                .erased_callable, .dynamic, .closure, .ptr => .itself,
                // An opaque pointer is a type table word, a descriptor, or a
                // capture record.
                .scalar => if (idx == .opaque_ptr) .itself else .none,
                .zst, .hole, .list_of_zst, .box_of_zst => .none,
                .list, .box => .{ .one = value.getIdx() },
                .struct_ => .{ .fields = value.getStruct().idx },
                .tag_union => .{ .variants = self.layouts.getTagUnionVariants(self.layouts.getTagUnionData(value.getTagUnion().idx)) },
            };
            if (parts == .itself) {
                self.holding.set(index);
                try found.append(self.arena, idx);
                continue;
            }
            const part_count: usize = switch (parts) {
                .itself, .none => 0,
                .one => 1,
                .fields => |struct_idx| self.layouts.getStructData(struct_idx).getFields().count,
                .variants => |variants| variants.len,
            };
            for (0..part_count) |position| {
                const part = switch (parts) {
                    .itself, .none => unreachable, // these have no parts to visit
                    .one => |only| only,
                    .fields => |struct_idx| field: {
                        if (self.layouts.getStructFieldIsPadding(struct_idx, @intCast(position))) continue;
                        break :field self.layouts.getStructFieldLayout(struct_idx, @intCast(position));
                    },
                    .variants => |variants| variants.get(@intCast(position)).payload_layout,
                };
                const chain = &first_parent[@backingInt(part)];
                const link: u32 = @intCast(parents.items.len);
                try parents.append(self.arena, .{ .layout = idx, .next = chain.* });
                chain.* = .some(link);
            }
        }
        while (found.pop()) |part| {
            var link = first_parent[@backingInt(part)];
            while (link.get()) |at| {
                const parent = parents.items[at];
                link = parent.next;
                if (self.holding.isSet(@backingInt(parent.layout))) continue;
                self.holding.set(@backingInt(parent.layout));
                try found.append(self.arena, parent.layout);
            }
        }
    }

    const Parts = union(enum) {
        none,
        itself,
        one: layout_mod.Idx,
        fields: layout_mod.StructIdx,
        variants: layout_mod.TagUnionVariant.SafeMultiList.Slice,
    };

    fn layoutHolds(self: *const Solver, idx: layout_mod.Idx) bool {
        return self.holding.isSet(@backingInt(idx));
    }

    /// The node of `local`, or null when it can hold no function value.
    fn localNode(self: *Solver, local: LocalId) Allocator.Error!?NodeId {
        const index = @backingInt(local);
        if (self.local_nodes.get(index)) |existing| return existing;
        if (!self.layoutHolds(self.store.localLayout(local))) return null;
        const node = try self.addNode();
        self.local_nodes.set(index, node);
        return node;
    }

    /// The node of a part of a value, a local or a static data slot.
    fn partNode(self: *Solver, part: anytype) Allocator.Error!?NodeId {
        if (@TypeOf(part) == LocalId) return try self.localNode(part);
        if (!self.layoutHolds(self.result.static_data_values.items[@backingInt(part)].layout_idx)) return null;
        return try self.slotNode(part);
    }

    /// The node of what `proc` returns, or null when it can hold no function
    /// value.
    fn resultNode(self: *Solver, proc: ProcId) Allocator.Error!?NodeId {
        const index = @backingInt(proc);
        if (self.result_nodes.get(index)) |existing| return existing;
        if (!self.layoutHolds(self.store.getProcSpecImmediate(proc).ret_layout)) return null;
        const node = try self.addNode();
        self.result_nodes.set(index, node);
        return node;
    }

    fn partAt(parts: anytype, index: usize) if (@TypeOf(parts) == []const StaticId) StaticId else LocalId {
        if (@TypeOf(parts) == []const StaticId or @TypeOf(parts) == []const LocalId) return parts[index];
        return GuardedList.at(parts, index);
    }

    /// `node` holds a product of `parts`, which are locals or slots.
    fn holdProduct(self: *Solver, node: NodeId, parts: anytype) Allocator.Error!void {
        if (parts.len == 1) {
            if (try self.partNode(partAt(parts, 0))) |part| try self.addCopy(part, node);
            return;
        }
        const fields = try self.arena.alloc(OptionalNode, parts.len);
        var any = false;
        for (fields, 0..) |*field, index| {
            field.* = .of(try self.partNode(partAt(parts, index)));
            any = any or field.get() != null;
        }
        if (any) try self.hold(node, try self.addShape(.{ .product = fields }));
    }

    /// `node` holds a list with `parts`, which are locals or slots, among its
    /// items.
    fn holdList(self: *Solver, node: NodeId, parts: anytype) Allocator.Error!void {
        const items = try self.addNode();
        for (0..parts.len) |index| {
            if (try self.partNode(partAt(parts, index))) |part| try self.addCopy(part, items);
        }
        try self.hold(node, try self.addShape(.{ .list = items }));
    }

    /// `node` holds a list with `item` among its items.
    fn holdItem(self: *Solver, node: NodeId, item: LocalId) Allocator.Error!void {
        const items = try self.localNode(item) orelse return;
        try self.hold(node, try self.addShape(.{ .list = items }));
    }

    /// The node holding the values of `parts`, or null when none of them can
    /// hold a function value.
    fn joinLocals(self: *Solver, parts: []const LocalId) Allocator.Error!?NodeId {
        var joined: ?NodeId = null;
        var made = false;
        for (parts) |part| {
            const node = try self.localNode(part) orelse continue;
            const first = joined orelse {
                joined = node;
                continue;
            };
            if (!made) {
                made = true;
                joined = try self.addNode();
                try self.addCopy(first, joined.?);
            }
            try self.addCopy(node, joined.?);
        }
        return joined;
    }

    /// `node` holds some part of the values of `parts`.
    fn holdPart(self: *Solver, node: NodeId, parts: []const LocalId) Allocator.Error!void {
        try self.hold(node, try self.partShape(try self.joinLocals(parts) orelse return));
    }

    /// How many fields hold values in the struct layout `idx`, or null when it
    /// is no struct.
    fn structFieldCount(self: *const Solver, idx: layout_mod.Idx) ?usize {
        const value = self.layouts.getLayout(idx);
        if (value.tag != .struct_) return null;
        const struct_idx = value.getStruct().idx;
        const count = self.layouts.getStructData(struct_idx).getFields().count;
        var fields: usize = 0;
        for (0..count) |position| {
            if (!self.layouts.getStructFieldIsPadding(struct_idx, @intCast(position))) fields += 1;
        }
        return fields;
    }

    /// Whether a value of layout `idx` read as a product may have one field.
    fn maybeSingle(self: *const Solver, idx: layout_mod.Idx) bool {
        const fields = self.structFieldCount(idx) orelse return true;
        return fields == 1;
    }

    /// How a read of field `index` of `source` selects its field.
    fn fieldOf(self: *Solver, source: LocalId, index: u32) Select {
        const local = self.store.getLocal(source);
        if (local.dyn == null) return .{ .index = .some(index), .single = self.maybeSingle(local.layout_idx) };
        const product = self.store.optionalStmtRow(local.product) orelse return .{ .index = .some(index), .single = true };
        // An open row's fields are at the positions its descriptor gives
        // them, and its last field is the rest of the record.
        if (!product.positions.isEmpty()) return .{ .index = .none, .single = true };
        return .{ .index = .some(index), .single = product.layouts.len == 1 };
    }

    fn payloadField(self: *Solver, source: LocalId, op: LIR.RefOp) Select {
        const value = self.layouts.getLayout(self.store.localLayout(source));
        if (value.tag != .tag_union) return .{ .index = .some(op.index), .single = true };
        const variants = self.layouts.getTagUnionVariants(self.layouts.getTagUnionData(value.getTagUnion().idx));
        return .{ .index = .some(op.index), .single = self.maybeSingle(variants.get(op.variant_index).payload_layout) };
    }

    // -- Procedures --

    fn enter(self: *Solver, proc: ProcId) Allocator.Error!void {
        if (self.entered.isSet(@backingInt(proc))) return;
        self.entered.set(@backingInt(proc));
        try self.to_walk.append(self.arena, proc);
    }

    fn enterFromHost(self: *Solver, proc: ProcId) Allocator.Error!void {
        try self.enter(proc);
        const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(proc).args);
        for (0..params.len) |index| {
            if (try self.localNode(GuardedList.at(params, index))) |node| try self.hold(node, self.host_part);
        }
        if (try self.resultNode(proc)) |node| try self.addCopy(node, self.host);
    }

    /// Enter the worker of a called function value.
    fn enterCallable(self: *Solver, proc: ProcId, capture: ?NodeId, args: ?NodeId, result_node: ?NodeId) Allocator.Error!void {
        const spec = self.store.getProcSpecImmediate(proc).*;
        if (spec.abi != .erased_record) uncalledInvariant("a function value's worker has another ABI");
        try self.enter(proc);
        const capture_param = spec.erased_capture_arg.get() orelse uncalledInvariant("a function value's worker takes no captures");
        const reuse_param = spec.erased_reuse_arg.get();
        if (capture) |from| if (try self.localNode(capture_param)) |to| try self.addCopy(from, to);
        const params = self.store.getLocalSpan(spec.args);
        if (args) |from| for (0..params.len) |index| {
            const param = GuardedList.at(params, index);
            if (param == capture_param or (reuse_param != null and param == reuse_param.?)) continue;
            if (try self.localNode(param)) |to| try self.addCopy(from, to);
        };
        if (result_node) |to| if (try self.resultNode(proc)) |from| try self.addCopy(from, to);
    }

    fn walkProc(self: *Solver, proc: ProcId) Allocator.Error!void {
        const spec = self.store.getProcSpecImmediate(proc).*;
        const returned = try self.resultNode(proc);
        const body = spec.body.get() orelse {
            // The host's own code, or another object's.
            const params = self.store.getLocalSpan(spec.args);
            for (0..params.len) |index| {
                if (try self.localNode(GuardedList.at(params, index))) |node| try self.addCopy(node, self.host);
            }
            if (returned) |node| try self.hold(node, self.host_part);
            return;
        };
        if (spec.dyn_result.get()) |storage| if (try self.localNode(storage)) |node| if (returned) |to| try self.addCopy(node, to);
        if (builtin.mode == .debug and self.visited.isSet(@backingInt(body))) uncalledInvariant("two procedures share a body");
        try self.walk.append(self.arena, body);
        const join_points = self.store.getJoinPointSpan(spec.join_points);
        for (0..join_points.len) |index| try self.walk.append(self.arena, GuardedList.at(join_points, index).body);
        while (self.walk.pop()) |stmt_id| {
            const index = @backingInt(stmt_id);
            if (self.visited.isSet(index)) continue;
            self.visited.set(index);
            try BodyClone.appendSuccessors(self.store, &self.walk, stmt_id, self.arena);
            const stmt = self.store.getCFStmt(stmt_id);
            try self.notePacking(proc, stmt_id, stmt);
            try self.readStmt(stmt, returned);
        }
    }

    /// Record the function value `stmt` builds. Lowering builds a dynamic
    /// capture record in a local of its own, in the statement before the one
    /// that consumes it, so the two are recorded together.
    fn notePacking(self: *Solver, owner: ProcId, stmt_id: LIR.CFStmtId, stmt: LIR.CFStmt) Allocator.Error!void {
        if (stmt == .assign_packed_erased_fn) {
            const pack = stmt.assign_packed_erased_fn;
            return self.packings.append(self.arena, .{
                .owner = owner,
                .stmt = stmt_id,
                .target = pack.target,
                .next = pack.next,
                .worker = self.store.stmtRow(pack.data).proc,
            });
        }
        if (stmt != .dyn) return;
        const op = self.store.stmtRow(stmt.dyn.data);
        if (op == .closure) return self.packings.append(self.arena, .{
            .owner = owner,
            .stmt = stmt_id,
            .target = stmt.dyn.target orelse uncalledInvariant("a packing has no target"),
            .next = stmt.dyn.next,
            .worker = op.closure.proc,
        });
        if (op != .record) return;
        const consumer = self.store.getCFStmt(stmt.dyn.next);
        if (consumer != .dyn) return;
        const consumed = self.store.stmtRow(consumer.dyn.data);
        if (consumed != .closure or consumed.closure.capture != stmt.dyn.target) return;
        try self.packings.append(self.arena, .{
            .owner = owner,
            .stmt = stmt.dyn.next,
            .target = consumer.dyn.target orelse uncalledInvariant("a packing has no target"),
            .next = consumer.dyn.next,
            .worker = consumed.closure.proc,
            .record = .{ .stmt = stmt_id, .local = consumed.closure.capture },
        });
    }

    fn copyLocal(self: *Solver, from: LocalId, to: LocalId) Allocator.Error!void {
        const target = try self.localNode(to) orelse return;
        if (try self.localNode(from)) |source| try self.addCopy(source, target);
    }

    fn readStmt(self: *Solver, stmt: LIR.CFStmt, returned: ?NodeId) Allocator.Error!void {
        switch (stmt) {
            .assign_ref => |s| {
                const to = try self.localNode(s.target) orelse return;
                const source = try self.localNode(s.op.source) orelse return;
                switch (s.op.kind) {
                    .local, .nominal, .list_reinterpret => try self.addCopy(source, to),
                    .discriminant => {},
                    .field => try self.readValues(source, .{ .field = self.fieldOf(s.op.source, s.op.index) }, to),
                    .tag_payload => try self.readValues(source, .{ .payload = .{ .discriminant = .some(s.op.tag_discriminant), .field = self.payloadField(s.op.source, s.op) } }, to),
                    .tag_payload_struct => try self.readValues(source, .{ .payload = .{ .discriminant = .some(s.op.tag_discriminant), .field = null } }, to),
                }
            },
            .set_local => |s| try self.copyLocal(s.value, s.target),
            .assign_literal => |s| {
                const to = try self.localNode(s.target) orelse return;
                switch (s.value) {
                    .static_data => |read| try self.addCopy(try self.slotNode(read.id), to),
                    .proc_ref => uncalledInvariant("a body reads a procedure's address"),
                    .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal => {},
                }
            },
            .assign_call => |s| {
                try self.enter(s.proc);
                const params = self.store.getLocalSpan(self.store.getProcSpecImmediate(s.proc).args);
                const args = self.store.getLocalSpan(s.args);
                if (params.len != args.len) uncalledInvariant("a call and its procedure have different argument counts");
                for (0..args.len) |index| try self.copyLocal(GuardedList.at(args, index), GuardedList.at(params, index));
                const to = try self.localNode(s.target) orelse return;
                if (try self.resultNode(s.proc)) |from| try self.addCopy(from, to);
            },
            .assign_call_erased => uncalledInvariant("a body calls a function value outside the packed-record ABI"),
            .assign_packed_erased_fn => |s| {
                const data = self.store.stmtRow(s.data);
                try self.holdCallable(s.target, data.proc, data.capture.get());
            },
            .assign_low_level => |s| try self.readLowLevel(s),
            .assign_list => |s| if (try self.localNode(s.target)) |node| try self.holdList(node, self.store.getLocalSpan(s.elems)),
            .assign_struct => |s| if (try self.localNode(s.target)) |node| {
                const fields = self.store.getLocalSpan(s.fields);
                if (builtin.mode == .debug and self.store.getLocal(s.target).dyn == null) {
                    if (self.structFieldCount(self.store.localLayout(s.target))) |count| {
                        if (count != fields.len) uncalledInvariant("a struct is built from another number of fields than its layout has");
                    }
                }
                try self.holdProduct(node, fields);
            },
            .assign_tag => |s| if (try self.localNode(s.target)) |node| try self.holdTag(node, s.discriminant, s.payload),
            .store_struct => |s| if (try self.localNode(s.dest)) |node| try self.holdProduct(node, self.store.getLocalSpan(s.fields)),
            .store_tag => |s| if (try self.localNode(s.dest)) |node| try self.holdTag(node, s.discriminant, s.payload),
            .dyn => |s| try self.readDyn(s.target, self.store.stmtRow(s.data)),
            .ret => |s| if (returned) |to| {
                if (try self.localNode(s.value)) |from| try self.addCopy(from, to);
            },
            .init_uninitialized,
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
            => {},
        }
    }

    fn holdCallable(self: *Solver, target: LocalId, proc: ProcId, capture: ?LocalId) Allocator.Error!void {
        const node = try self.localNode(target) orelse uncalledInvariant("a function value's layout holds none");
        const captured = if (capture) |record| try self.localNode(record) else null;
        try self.hold(node, try self.addShape(.{ .callable = .{ .proc = proc, .capture = .of(captured) } }));
    }

    fn holdTag(self: *Solver, node: NodeId, discriminant: u32, payload: ?LocalId) Allocator.Error!void {
        const value = try self.localNode(payload orelse return) orelse return;
        try self.hold(node, try self.addShape(.{ .tag = .{ .discriminant = .some(discriminant), .payload = .some(value) } }));
    }

    fn readLowLevel(self: *Solver, s: @FieldType(LIR.CFStmt, "assign_low_level")) Allocator.Error!void {
        const args = self.store.getLocalSpan(s.args);
        if (s.op.rcEffect().args_stored_into != 0) uncalledInvariant("a body stores through an address before TRMC");
        const to = try self.localNode(s.target) orelse return;
        // Every operation says which operands its result may hold.
        const held = s.op.resultMayHoldArgMask();
        if (held == 0) return;
        if (same_value_ops.contains(s.op)) return self.copyLocal(GuardedList.at(args, 0), s.target);
        if (item_ops.contains(s.op)) {
            if (try self.localNode(GuardedList.at(args, 0))) |list| try self.readValues(list, .item, to);
            return;
        }
        if (add_item_ops.contains(s.op) or set_item_ops.contains(s.op)) {
            try self.copyLocal(GuardedList.at(args, 0), s.target);
            return self.holdItem(to, GuardedList.at(args, if (add_item_ops.contains(s.op)) 1 else 2));
        }
        if (s.op == .list_concat or s.op == .list_append_sublist) {
            try self.copyLocal(GuardedList.at(args, 0), s.target);
            return self.copyLocal(GuardedList.at(args, 1), s.target);
        }
        // The result holds some part of those operands.
        const operands = try self.arena.alloc(LocalId, @popCount(held));
        var count: usize = 0;
        for (0..args.len) |index| {
            if (held & (@as(u64, 1) << @intCast(index)) == 0) continue;
            operands[count] = GuardedList.at(args, index);
            count += 1;
        }
        try self.holdPart(to, operands[0..count]);
    }

    const LowLevelSet = std.EnumSet(LIR.LowLevel);

    /// The result is the first operand as this analysis sees it: its items
    /// may be fewer or in another order, a box and its payload are one value
    /// (the runtime boxes a recursive field's slot without a statement saying
    /// so), and a capture load's first operand addresses the captures.
    const same_value_ops: LowLevelSet = .initMany(&.{
        .box_box,
        .box_unbox,
        .box_unbox_borrowed,
        .box_prepare_update,
        .erased_capture_load,
        .erased_capture_load_borrowed,
        .erased_capture_take,
        .list_drop_at,
        .list_sublist,
        .list_sublist_borrowed,
        .list_swap,
        .list_reverse,
        .list_reserve,
        .list_reserve_for_append,
        .list_release_excess_capacity,
        .list_clear,
        .list_append_range_within,
        .list_append_range_within_unsafe,
        .list_copy_range_within,
        .list_map_prepare_reuse,
        .list_map_cast_unsafe,
        .list_set_len_unsafe,
    });

    /// The result is an item of the first operand.
    const item_ops: LowLevelSet = .initMany(&.{ .list_get_unsafe, .list_move_out_unsafe, .list_map_extract_unsafe });

    /// The result is the first operand with the second among its items.
    const add_item_ops: LowLevelSet = .initMany(&.{ .list_append_unsafe, .list_prepend });

    /// The result is the first operand with the third among its items.
    const set_item_ops: LowLevelSet = .initMany(&.{ .list_set, .list_set_in_place_unsafe, .list_map_write_unsafe });

    fn dynField(index: LIR.DynIndex) Select {
        return .{
            .index = switch (index) {
                .immediate => |value| .some(value),
                .local => .none,
            },
            .single = true,
        };
    }

    fn readDyn(self: *Solver, target: ?LocalId, op: LIR.DynOp) Allocator.Error!void {
        switch (op) {
            .eq => |eq| return self.readDescribed(eq.desc, &.{ eq.lhs, eq.rhs }),
            .hash => |hash| return self.readDescribed(hash.desc, &.{hash.value}),
            .inspect => |inspect| return self.readDescribed(inspect.desc, &.{inspect.value}),
            .call_erased => |call| {
                const closure = try self.localNode(call.closure) orelse uncalledInvariant("a called value's layout holds no function value");
                const args = if (call.args) |record| try self.localNode(record) else null;
                const result_node = if (target) |local| try self.localNode(local) else null;
                return self.callValues(closure, args, result_node);
            },
            .closure => |closure| return self.holdCallable(target orelse uncalledInvariant("a packing has no target"), closure.proc, closure.capture),
            .frame_alloc, .erased_slot => return,
            .table_entry, .copy, .field_addr, .list_item_addr, .box_payload_addr, .tag_discriminant, .tag_payload_addr, .record, .record_update, .tag, .list, .box, .view, .adapt => {},
        }
        const to_local = target orelse uncalledInvariant("a dynamic operation has no target");
        const to = try self.localNode(to_local) orelse return;
        switch (op) {
            .table_entry => |entry| if (try self.localNode(entry.table)) |table| {
                try self.readValues(table, .{ .word = entry.index }, to);
            },
            .copy => |copy| try self.copyLocal(copy.src, to_local),
            .field_addr => |field| if (try self.localNode(field.base)) |source| {
                try self.readValues(source, .{ .field = dynField(field.field_index) }, to);
            },
            .list_item_addr => |item| if (try self.localNode(item.list)) |list| try self.readValues(list, .item, to),
            .box_payload_addr => |payload| try self.copyLocal(payload.box, to_local),
            .tag_payload_addr => |payload| if (try self.localNode(payload.base)) |source| {
                try self.readValues(source, .{ .payload = .{ .discriminant = .none, .field = .{ .index = .some(payload.payload_index), .single = true } } }, to);
            },
            .record => |record| try self.holdProduct(to, self.store.getLocalSpan(record.fields)),
            .record_update => |update| {
                const values = self.store.getLocalSpan(update.values);
                const operands = try self.arena.alloc(LocalId, values.len + 1);
                operands[0] = update.base;
                for (operands[1..], 0..) |*operand, index| operand.* = GuardedList.at(values, index);
                try self.holdPart(to, operands);
            },
            .tag => |tag| {
                const payload = try self.addNode();
                try self.holdProduct(payload, self.store.getLocalSpan(tag.payloads));
                try self.hold(to, try self.addShape(.{ .tag = .{ .discriminant = .none, .payload = .some(payload) } }));
            },
            .list => |list| try self.holdList(to, self.store.getLocalSpan(list.elems)),
            .box => |box| try self.copyLocal(box.payload, to_local),
            .view => |view| try self.copyLocal(view.address, to_local),
            .adapt => |adapt| try self.holdPart(to, &.{adapt.src}),
            .tag_discriminant => {},
            .eq, .hash, .inspect, .call_erased, .closure, .frame_alloc, .erased_slot => unreachable, // handled above
        }
    }

    fn readDescribed(self: *Solver, desc: LocalId, operands: []const LocalId) Allocator.Error!void {
        const descriptor = try self.localNode(desc) orelse uncalledInvariant("a descriptor is not an address");
        const described = (try self.useValues(descriptor, .describe)).at;
        for (operands) |operand| {
            if (try self.localNode(operand)) |node| try self.addCopy(node, described);
        }
    }
};

/// Point every function value of an unentered worker at one worker that
/// captures nothing and whose body is `runtime_error`. A dynamic capture
/// record goes with the function value it was built for.
fn rewrite(solver: *Solver) Allocator.Error!void {
    const result = solver.result;
    const store = solver.store;
    var uncalled: Uncalled = .{ .solver = solver };
    // The packings of a procedure are together.
    var dropped_records: std.DynamicBitSetUnmanaged = try .initEmpty(solver.arena, store.localCount());
    var owner_drops = false;
    for (solver.packings.items, 0..) |packing, index| {
        if (!solver.entered.isSet(@backingInt(packing.worker))) {
            const target = packing.target;
            const literal: LIR.CFStmt = .{ .assign_literal = .{
                .target = target,
                .value = .{ .static_data = .{ .id = try uncalled.slot(packing.worker, store.localLayout(target)) } },
                .next = packing.next,
            } };
            if (packing.record) |record| {
                store.getCFStmtPtr(record.stmt).* = literal;
                dropped_records.set(@backingInt(record.local));
                owner_drops = true;
            } else store.getCFStmtPtr(packing.stmt).* = literal;
        }
        const last = index + 1 == solver.packings.items.len or solver.packings.items[index + 1].owner != packing.owner;
        if (!last or !owner_drops) continue;
        const spec = store.getProcSpecPtr(packing.owner);
        const locals = store.getLocalSpan(spec.frame_locals);
        var kept: std.ArrayList(LocalId) = try .initCapacity(solver.arena, locals.len);
        for (0..locals.len) |at| {
            const local = GuardedList.at(locals, at);
            if (!dropped_records.isSet(@backingInt(local))) kept.appendAssumeCapacity(local);
        }
        spec.frame_locals = try store.addLocalSpan(kept.items);
        owner_drops = false;
    }
    for (result.static_data_values.items) |*value| {
        if (value.callable.get()) |proc| {
            if (!solver.entered.isSet(@backingInt(proc))) value.callable = .some(try uncalled.worker(proc));
        }
        if (value.parts) |*parts| if (parts.kind == .callable) {
            const proc = parts.kind.callable.proc;
            if (solver.entered.isSet(@backingInt(proc))) continue;
            parts.kind = .{ .callable = .{ .proc = try uncalled.worker(proc) } };
            store.allocator.free(parts.children);
            parts.children = &.{};
        };
    }
    for (solver.frozen.exports) |*item| {
        for (item.relocations) |relocation| {
            const proc = relocation.procedure.get() orelse continue;
            if (solver.entered.isSet(@backingInt(proc))) continue;
            try uncalled.retarget(solver.frozen.allocator, item, relocation.offset, proc);
            break;
        }
    }
}

/// The worker every uncalled function value names, chosen when the first one
/// is found.
const Uncalled = struct {
    solver: *Solver,
    proc: ?ProcId = null,
    shared: ?StaticId = null,

    fn worker(self: *Uncalled, unentered: ProcId) Allocator.Error!ProcId {
        if (self.proc) |proc| return proc;
        const store = self.solver.store;
        const spec = store.getProcSpecPtr(unentered);
        const body = spec.body.get() orelse uncalledInvariant("a function value's worker has no body");
        spec.join_points = .empty();
        spec.tail_calls = .none;
        try store.replaceCFStmt(body, .runtime_error, store.stmtOrigin(body));
        self.proc = unentered;
        return unentered;
    }

    fn slot(self: *Uncalled, unentered: ProcId, layout_idx: layout_mod.Idx) Allocator.Error!StaticId {
        if (self.shared) |shared| return shared;
        const result = self.solver.result;
        const shared: StaticId = @fromBackingInt(@intCast(result.static_data_values.items.len));
        try result.static_data_values.append(result.store.allocator, .{
            .initializer = .none,
            .layout_idx = layout_idx,
            .callable = .some(try self.worker(unentered)),
        });
        self.shared = shared;
        return shared;
    }

    /// Name the shared worker in the constant callable of `unentered` whose
    /// function pointer is at `offset` of `item`, and drop its captures.
    fn retarget(self: *Uncalled, allocator: Allocator, item: *LirProgram.StaticDataExport, offset: u64, unentered: ProcId) Allocator.Error!void {
        const proc = try self.worker(unentered);
        var kept: std.ArrayList(LirProgram.StaticDataRelocation) = try .initCapacity(allocator, item.relocations.len);
        errdefer kept.deinit(allocator);
        const name = try self.solver.store.getProcSpecImmediate(proc).identity.symbolName(allocator);
        errdefer allocator.free(name);
        for (item.relocations) |relocation| {
            if (relocation.offset == offset) {
                var renamed = relocation;
                renamed.procedure = .some(proc);
                renamed.target_symbol_name = name;
                renamed.owns_target_symbol_name = true;
                kept.appendAssumeCapacity(renamed);
            } else if (relocation.offset < offset) kept.appendAssumeCapacity(relocation);
        }
        const relocations = try kept.toOwnedSlice(allocator);
        for (item.relocations) |relocation| {
            if (relocation.offset >= offset and relocation.owns_target_symbol_name) allocator.free(relocation.target_symbol_name);
        }
        allocator.free(item.relocations);
        item.relocations = relocations;
    }
};
