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
    /// Any part of any value in a whole-value node (`Use.whole`).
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

const Use = union(enum) {
    /// The value is also at `to`.
    copy: NodeId,
    /// The value's field is at `to`.
    field: struct { select: Select, to: NodeId },
    /// The payload of the value's tag is at `to`: the whole payload, or one
    /// field of it.
    payload: struct { discriminant: collections.OptionalU32, field: ?Select, to: NodeId },
    /// Every item of the value is at `to`.
    item: NodeId,
    /// Word `index` of the type table at this address is at `to`.
    word: struct { index: u32, to: NodeId },
    /// The value is called with the argument block `args`.
    call: struct { args: OptionalNode, result: OptionalNode },
    /// This node holds every part of its values too, so a `part` shape naming
    /// it can stand for any of them.
    whole,
    /// Every part of the frozen value at this address is in the whole-value
    /// node `image`.
    image: NodeId,
    /// The runtime runs an operation this descriptor guides on the values of
    /// the whole-value node `operands`, calling the overrides it reaches.
    describes: NodeId,
};

const Node = struct {
    shapes: std.ArrayList(ShapeId) = .empty,
    uses: std.ArrayList(Use) = .empty,
    /// How many of `shapes` every use has been applied to.
    applied: u32 = 0,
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
    shapes: std.ArrayList(Shape) = .empty,
    held: std.AutoHashMapUnmanaged(struct { node: NodeId, shape: ShapeId }, void) = .empty,
    copies: std.AutoHashMapUnmanaged(Edge, void) = .empty,
    /// The uses each whole-value node has from `part` shapes naming it.
    /// Whole values can hold parts of each other.
    whole_uses: std.AutoHashMapUnmanaged(struct { whole: NodeId, use: Use }, void) = .empty,
    pending: std.ArrayList(NodeId) = .empty,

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
    /// The whole-value node of the operands of each constant descriptor.
    described: collections.OptionalIndexColumn(NodeId),
    /// Which frozen constants each whole-value node holds the parts of.
    imaged: std.AutoHashMapUnmanaged(struct { constant: ConstantId, whole: NodeId }, void) = .empty,
    /// The export of each static data slot frozen data defines.
    slot_exports: collections.OptionalIndexColumn(ConstantId),

    /// Captures of constant callables whose values are yet to be read, and
    /// static data slots whose nodes are yet to be filled: constants nest as
    /// deeply as the program writes them.
    to_image: std.ArrayList(struct { whole: NodeId, relocation: LirProgram.StaticDataRelocation }) = .empty,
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
            .entered = try .initEmpty(arena, store.procSpecCount()),
            .visited = try .initEmpty(arena, store.cfStmtCount()),
        };
        try self.findHoldingLayouts();
        for (frozen.exports, 0..) |item, index| {
            if (item.value_id) |id| self.slot_exports.set(@backingInt(id), @fromBackingInt(@intCast(index)));
        }
        self.host = try self.addWholeNode();
        self.host_part = try self.addShape(.{ .part = self.host });
        try self.addUse(self.host, .{ .call = .{ .args = .some(try self.nodeOf(self.host_part)), .result = .some(self.host) } });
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
            if (self.pending.pop()) |node| {
                try self.settle(node);
            } else if (self.to_image.pop()) |captured| {
                try self.holdImage(captured.whole, captured.relocation);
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
        return id;
    }

    fn addWholeNode(self: *Solver) Allocator.Error!NodeId {
        const node = try self.addNode();
        try self.addUse(node, .whole);
        return node;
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

    fn hold(self: *Solver, node: NodeId, shape: ShapeId) Allocator.Error!void {
        if ((try self.held.getOrPut(self.arena, .{ .node = node, .shape = shape })).found_existing) return;
        const entry = &self.nodes.items[@backingInt(node)];
        if (entry.applied == entry.shapes.items.len) try self.pending.append(self.arena, node);
        try entry.shapes.append(self.arena, shape);
    }

    fn addCopy(self: *Solver, from: NodeId, to: NodeId) Allocator.Error!void {
        if (from == to) return;
        if ((try self.copies.getOrPut(self.arena, .{ .from = from, .to = to })).found_existing) return;
        try self.addUse(from, .{ .copy = to });
    }

    fn addUse(self: *Solver, node: NodeId, use: Use) Allocator.Error!void {
        try self.nodes.items[@backingInt(node)].uses.append(self.arena, use);
        var index: usize = 0;
        while (index < self.nodes.items[@backingInt(node)].applied) : (index += 1) {
            try self.apply(node, use, self.nodes.items[@backingInt(node)].shapes.items[index]);
        }
    }

    /// Use whichever parts of the values in `whole` a `part` shape stands for.
    fn useWhole(self: *Solver, whole: NodeId, use: Use) Allocator.Error!void {
        if ((try self.whole_uses.getOrPut(self.arena, .{ .whole = whole, .use = use })).found_existing) return;
        try self.addUse(whole, use);
    }

    /// Apply every use of `node` to the shapes that reached it since it last
    /// settled. A use added while a shape is applied applies itself to it.
    fn settle(self: *Solver, node: NodeId) Allocator.Error!void {
        while (true) {
            const entry = &self.nodes.items[@backingInt(node)];
            if (entry.applied == entry.shapes.items.len) return;
            const shape = entry.shapes.items[entry.applied];
            entry.applied += 1;
            const use_count = entry.uses.items.len;
            for (0..use_count) |index| {
                try self.apply(node, self.nodes.items[@backingInt(node)].uses.items[index], shape);
            }
        }
    }

    fn apply(self: *Solver, node: NodeId, use: Use, shape_id: ShapeId) Allocator.Error!void {
        const shape = self.shapes.items[@backingInt(shape_id)];
        switch (use) {
            .copy => |to| try self.hold(to, shape_id),
            .field => |read| try self.applyField(read.select, read.to, shape_id),
            .payload => |read| switch (shape) {
                .tag => |tag| {
                    const payload = tag.payload.get() orelse return;
                    if (tag.discriminant.get()) |made| {
                        if (read.discriminant.get()) |wanted| if (made != wanted) return;
                    }
                    if (read.field) |select| {
                        try self.addUse(payload, .{ .field = .{ .select = select, .to = read.to } });
                    } else try self.addCopy(payload, read.to);
                },
                .part => try self.hold(read.to, shape_id),
                .product, .list, .callable, .constant => {},
            },
            .item => |to| switch (shape) {
                .list => |items| try self.addCopy(items, to),
                .part => try self.hold(to, shape_id),
                .product, .tag, .callable, .constant => {},
            },
            .word => |read| switch (shape) {
                .constant => |address| {
                    const offset = address.offset + LIR.tableEntryOffset(read.index, self.pointerSize());
                    if (try self.relocationAt(.{ .constant = address.constant, .offset = offset })) |relocation| try self.holdTarget(read.to, relocation);
                },
                .part => |whole| try self.useWhole(whole, use),
                .product, .tag, .list, .callable => {},
            },
            .call => |call| switch (shape) {
                .callable => |callable| try self.enterCallable(callable.proc, callable.capture, call.args, call.result),
                .part => |whole| try self.useWhole(whole, use),
                .product, .tag, .list, .constant => {},
            },
            // A callable's captures are read by its worker alone, and a
            // constant's words by type table reads alone.
            .whole => switch (shape) {
                .product => |fields| for (fields) |field| {
                    if (field.get()) |part| try self.addCopy(part, node);
                },
                .tag => |tag| if (tag.payload.get()) |payload| try self.addCopy(payload, node),
                .list => |items| try self.addCopy(items, node),
                .callable, .constant, .part => {},
            },
            .image => |whole| switch (shape) {
                .constant => |address| {
                    if ((try self.imaged.getOrPut(self.arena, .{ .constant = address.constant, .whole = whole })).found_existing) return;
                    for (self.constantExport(address.constant).relocations) |relocation| try self.holdImage(whole, relocation);
                },
                .product, .tag, .list, .callable, .part => {},
            },
            .describes => |operands| switch (shape) {
                .constant => |address| try self.describe(address.constant, operands),
                .part => |whole| try self.useWhole(whole, use),
                .product, .tag, .list, .callable => {},
            },
        }
    }

    fn applyField(self: *Solver, select: Select, to: NodeId, shape_id: ShapeId) Allocator.Error!void {
        if (select.single) try self.hold(to, shape_id);
        switch (self.shapes.items[@backingInt(shape_id)]) {
            .product => |fields| if (select.index.get()) |index| {
                if (index < fields.len) {
                    if (fields[index].get()) |field| try self.addCopy(field, to);
                }
            } else for (fields) |field| {
                if (field.get()) |part| try self.addCopy(part, to);
            },
            .part => try self.hold(to, shape_id),
            .tag, .list, .callable, .constant => {},
        }
    }

    // -- Constants --

    fn pointerSize(self: *const Solver) u32 {
        return self.layouts.targetUsize().size();
    }

    fn constantExport(self: *const Solver, id: ConstantId) *const LirProgram.StaticDataExport {
        return &self.frozen.exports[@backingInt(id)];
    }

    fn holdTarget(self: *Solver, to: NodeId, relocation: LirProgram.StaticDataRelocation) Allocator.Error!void {
        const constant = switch (relocation.target) {
            .data_symbol => |id| id,
            .named => return,
        };
        const base_offset = self.constantExport(constant).symbol_offset;
        const offset: u64 = @intCast(@as(i64, base_offset) + relocation.addend);
        try self.hold(to, try self.addressShape(.{ .constant = constant, .offset = offset }));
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
        const captures = try self.addWholeNode();
        const capture = try self.nodeOf(try self.addShape(.{ .part = captures }));
        const shape = try self.addShape(.{ .callable = .{ .proc = proc, .capture = .some(capture) } });
        try self.address_shapes.put(self.arena, address, shape);
        for (self.constantExport(address.constant).relocations) |captured| {
            if (captured.offset >= address.offset + capture_offset) try self.to_image.append(self.arena, .{ .whole = captures, .relocation = captured });
        }
        return shape;
    }

    /// `whole` holds every part of the value whose bytes hold `relocation`,
    /// as far as the relocation leads.
    fn holdImage(self: *Solver, whole: NodeId, relocation: LirProgram.StaticDataRelocation) Allocator.Error!void {
        const target = try self.addNode();
        try self.holdTarget(target, relocation);
        try self.addCopy(target, whole);
        try self.addUse(target, .{ .image = whole });
    }

    /// The runtime walks `constant`, a descriptor, over the values of
    /// `operands`, and the descriptors it names over their parts.
    fn describe(self: *Solver, constant: ConstantId, operands: NodeId) Allocator.Error!void {
        if (self.described.get(@backingInt(constant))) |existing| return self.addCopy(operands, existing);
        const whole = try self.addWholeNode();
        self.described.set(@backingInt(constant), whole);
        try self.addCopy(operands, whole);
        const args = try self.nodeOf(try self.addShape(.{ .part = whole }));
        for (self.constantExport(constant).relocations) |relocation| {
            const target = try self.addNode();
            try self.holdTarget(target, relocation);
            try self.addUse(target, .{ .call = .{ .args = .some(args), .result = .none } });
            try self.addUse(target, .{ .describes = whole });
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
                const whole = try self.addWholeNode();
                for (item.relocations) |relocation| try self.holdImage(whole, relocation);
                try self.hold(node, try self.addShape(.{ .part = whole }));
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

    /// The values of `parts`, which are locals, are in the whole-value node
    /// `whole`, made when the first of them can hold a function value.
    fn addToWhole(self: *Solver, whole: *?NodeId, parts: anytype) Allocator.Error!void {
        for (0..parts.len) |index| {
            const node = try self.localNode(partAt(parts, index)) orelse continue;
            if (whole.* == null) whole.* = try self.addWholeNode();
            try self.addCopy(node, whole.*.?);
        }
    }

    /// `node` holds some part of the values in `whole`.
    fn holdPart(self: *Solver, node: NodeId, whole: ?NodeId) Allocator.Error!void {
        try self.hold(node, try self.addShape(.{ .part = whole orelse return }));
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
    fn enterCallable(self: *Solver, proc: ProcId, capture: OptionalNode, args: OptionalNode, result_node: OptionalNode) Allocator.Error!void {
        const spec = self.store.getProcSpecImmediate(proc).*;
        if (spec.abi != .erased_record) uncalledInvariant("a function value's worker has another ABI");
        try self.enter(proc);
        const capture_param = spec.erased_capture_arg.get() orelse uncalledInvariant("a function value's worker takes no captures");
        const reuse_param = spec.erased_reuse_arg.get();
        if (capture.get()) |from| if (try self.localNode(capture_param)) |to| try self.addCopy(from, to);
        const params = self.store.getLocalSpan(spec.args);
        if (args.get()) |from| for (0..params.len) |index| {
            const param = GuardedList.at(params, index);
            if (param == capture_param or (reuse_param != null and param == reuse_param.?)) continue;
            if (try self.localNode(param)) |to| try self.addCopy(from, to);
        };
        if (result_node.get()) |to| if (try self.resultNode(proc)) |from| try self.addCopy(from, to);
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
                    .field => try self.addUse(source, .{ .field = .{ .select = self.fieldOf(s.op.source, s.op.index), .to = to } }),
                    .tag_payload => try self.addUse(source, .{ .payload = .{ .discriminant = .some(s.op.tag_discriminant), .field = self.payloadField(s.op.source, s.op), .to = to } }),
                    .tag_payload_struct => try self.addUse(source, .{ .payload = .{ .discriminant = .some(s.op.tag_discriminant), .field = null, .to = to } }),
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
            if (try self.localNode(GuardedList.at(args, 0))) |list| try self.addUse(list, .{ .item = to });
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
        var whole: ?NodeId = null;
        for (0..args.len) |index| {
            if (held & (@as(u64, 1) << @intCast(index)) == 0) continue;
            try self.addToWhole(&whole, @as([]const LocalId, &.{GuardedList.at(args, index)}));
        }
        try self.holdPart(to, whole);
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
                return self.addUse(closure, .{ .call = .{ .args = .of(args), .result = .of(result_node) } });
            },
            .closure => |closure| return self.holdCallable(target orelse uncalledInvariant("a packing has no target"), closure.proc, closure.capture),
            .frame_alloc, .erased_slot => return,
            .table_entry, .copy, .field_addr, .list_item_addr, .box_payload_addr, .tag_discriminant, .tag_payload_addr, .record, .record_update, .tag, .list, .box, .view, .adapt => {},
        }
        const to_local = target orelse uncalledInvariant("a dynamic operation has no target");
        const to = try self.localNode(to_local) orelse return;
        switch (op) {
            .table_entry => |entry| if (try self.localNode(entry.table)) |table| {
                try self.addUse(table, .{ .word = .{ .index = entry.index, .to = to } });
            },
            .copy => |copy| try self.copyLocal(copy.src, to_local),
            .field_addr => |field| if (try self.localNode(field.base)) |source| {
                try self.addUse(source, .{ .field = .{ .select = dynField(field.field_index), .to = to } });
            },
            .list_item_addr => |item| if (try self.localNode(item.list)) |list| try self.addUse(list, .{ .item = to }),
            .box_payload_addr => |payload| try self.copyLocal(payload.box, to_local),
            .tag_payload_addr => |payload| if (try self.localNode(payload.base)) |source| {
                try self.addUse(source, .{ .payload = .{ .discriminant = .none, .field = .{ .index = .some(payload.payload_index), .single = true }, .to = to } });
            },
            .record => |record| try self.holdProduct(to, self.store.getLocalSpan(record.fields)),
            .record_update => |update| {
                var whole: ?NodeId = null;
                try self.addToWhole(&whole, @as([]const LocalId, &.{update.base}));
                try self.addToWhole(&whole, self.store.getLocalSpan(update.values));
                try self.holdPart(to, whole);
            },
            .tag => |tag| {
                const payload = try self.addNode();
                try self.holdProduct(payload, self.store.getLocalSpan(tag.payloads));
                try self.hold(to, try self.addShape(.{ .tag = .{ .discriminant = .none, .payload = .some(payload) } }));
            },
            .list => |list| try self.holdList(to, self.store.getLocalSpan(list.elems)),
            .box => |box| try self.copyLocal(box.payload, to_local),
            .view => |view| try self.copyLocal(view.address, to_local),
            .adapt => |adapt| {
                var whole: ?NodeId = null;
                try self.addToWhole(&whole, @as([]const LocalId, &.{adapt.src}));
                try self.holdPart(to, whole);
            },
            .tag_discriminant => {},
            .eq, .hash, .inspect, .call_erased, .closure, .frame_alloc, .erased_slot => unreachable, // handled above
        }
    }

    fn readDescribed(self: *Solver, desc: LocalId, operands: []const LocalId) Allocator.Error!void {
        const descriptor = try self.localNode(desc) orelse uncalledInvariant("a descriptor is not an address");
        var whole: ?NodeId = null;
        try self.addToWhole(&whole, operands);
        try self.addUse(descriptor, .{ .describes = whole orelse try self.addWholeNode() });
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
