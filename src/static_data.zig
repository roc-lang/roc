//! Target-layout readonly data symbols for internal constants and provided data.
//!
//! Static data exports are frozen from closed, construction-only LIR
//! initializer procedures using target-width symbolic memory.

const std = @import("std");
const builtin = @import("builtin");
const invariant = @import("base").invariant;
const collections = @import("collections");

const builtins = @import("builtins");
const check = @import("check");
const layout = @import("layout");
const lir = @import("lir");
const roc_target = @import("roc_target");

const Allocator = std.mem.Allocator;
const Checked = check.CheckedArtifact;
const CheckedModule = check.CheckedModule;
const GuardedList = @import("collections").GuardedList;

pub const StaticDataSymbolId = lir.Program.StaticDataSymbolId;
pub const StaticDataExport = lir.Program.StaticDataExport;
pub const StaticDataRelocation = lir.Program.StaticDataRelocation;

/// Debug-only counts of the work static data's walks do, read by the scaling
/// tests that pin their growth.
pub const work_counts = struct {
    /// Frozen nodes whose identity `mergeIdenticalNodes` hashes.
    pub var merge_node_hashes: u64 = 0;
    /// Dependencies a static value's evaluation checks for readiness: parts
    /// children and initializer statements.
    pub var static_dependency_checks: u64 = 0;
};

fn countWork(counter: *u64) void {
    if (builtin.mode == .debug) counter.* += 1;
}

/// Deterministic cross-object symbol for an atomic generated RC helper.
pub fn atomicRcHelperSymbolName(allocator: Allocator, layouts: *const layout.Store, helper: layout.RcHelperKey) Allocator.Error![]u8 {
    return try layout.rc_helper.symbolName(allocator, layouts, helper, .atomic);
}

/// Collect the distinct explicit RC-helper requirements in a static-data graph.
pub fn collectRequiredRcHelpers(
    allocator: Allocator,
    exports: []const StaticDataExport,
) Allocator.Error![]layout.RcHelperKey {
    return collectRcHelpers(allocator, exports, &.{});
}

/// CTFE must emit callbacks its not-yet-materialized callable results may publish.
pub fn collectEvaluationRcHelpers(
    allocator: Allocator,
    exports: []const StaticDataExport,
    sets: []const lir.Program.ErasedFns,
) Allocator.Error![]layout.RcHelperKey {
    return collectRcHelpers(allocator, exports, sets);
}

fn collectRcHelpers(allocator: Allocator, exports: []const StaticDataExport, sets: []const lir.Program.ErasedFns) Allocator.Error![]layout.RcHelperKey {
    var seen = std.AutoHashMap(u64, void).init(allocator);
    defer seen.deinit();
    var result = std.ArrayList(layout.RcHelperKey).empty;
    errdefer result.deinit(allocator);

    for (exports) |data_export| {
        for (data_export.relocations) |relocation| {
            const helper = relocation.rc_helper orelse continue;
            const gop = try seen.getOrPut(helper.encode());
            if (gop.found_existing) continue;
            try result.append(allocator, helper);
        }
    }
    for (sets) |set| for (set.entries) |entry| {
        const drop = switch (entry.on_drop) {
            .none => continue,
            .rc_helper => |helper| helper,
        };
        for ([_]layout.RcHelperKey{ drop, .{ .op = .incref, .layout_idx = drop.layout_idx } }) |helper| {
            const gop = try seen.getOrPut(helper.encode());
            if (!gop.found_existing) try result.append(allocator, helper);
        }
    };

    return try result.toOwnedSlice(allocator);
}

/// Collect the distinct LIR procedures a static-data graph names by symbol.
///
/// A procedure an object outside the code module references by name has to keep
/// external linkage; every other one can stay internal to its module.
pub fn collectReferencedProcs(
    allocator: Allocator,
    exports: []const StaticDataExport,
) Allocator.Error![]lir.LIR.LirProcSpecId {
    var seen = std.AutoHashMap(u32, void).init(allocator);
    defer seen.deinit();
    var result = std.ArrayList(lir.LIR.LirProcSpecId).empty;
    errdefer result.deinit(allocator);

    for (exports) |data_export| {
        for (data_export.relocations) |relocation| {
            const proc = relocation.procedure.get() orelse continue;
            const gop = try seen.getOrPut(@backingInt(proc));
            if (gop.found_existing) continue;
            try result.append(allocator, proc);
        }
    }

    return try result.toOwnedSlice(allocator);
}

/// Deterministic object-file symbol name for an internal LIR procedure.
pub fn procSymbolName(allocator: Allocator, identity: lir.ProcIdentity) Allocator.Error![]u8 {
    return identity.symbolName(allocator);
}

/// Checked modules whose constants can become target static data.
pub const ModuleViews = struct {
    root: ?Checked.LoweringModuleView = null,
    imports: []const Checked.ImportedModuleView = &.{},
};

/// Why static data could not be materialized.
pub const MaterializationError = Allocator.Error || error{
    UnsupportedTarget,
};

const PointerTarget = struct {
    symbol: StaticDataSymbolId,
    symbol_name: []const u8,
    addend: i64,
};

const MaterializedValue = struct {
    bytes: []u8,
    alignment: u32,
    relocations: []StaticDataRelocation,
};

const SymbolicAllocationId = enum(u32) { _ };

const SymbolicRelocation = struct {
    const Target = union(enum) {
        allocation: SymbolicAllocationId,
        frozen_symbol: StaticDataSymbolId,
        /// The block of a stored image (`StaticInitializerMachine.image_blocks`).
        image_block: u32,
        procedure: lir.LIR.LirProcSpecId,
        rc_helper: layout.RcHelperKey,
    };

    offset: u32,
    target: Target,
    addend: i64 = 0,
    kind: StaticDataRelocation.Kind = .address,
    callable_capture_offset: ?u32 = null,
};

/// Exact target-width bytes produced by a closed static initializer.
///
/// Relocations keep pointers symbolic until the graph is frozen into backend
/// data exports; no host pointer is ever written into these bytes.
const SymbolicValue = struct {
    layout_idx: layout.Idx,
    bytes: []u8,
    relocations: std.ArrayList(SymbolicRelocation),
};

const SymbolicAllocation = struct {
    /// Views the payload of `node`.
    payload: SymbolicValue,
    alignment: u32,
    contains_refcounted: bool,
    list_element_count: ?usize,
    /// The allocation laid out as its frozen node holds it: `data_offset`
    /// bytes of header, then the payload. Allocated from the machine's child
    /// allocator, so freezing the allocation moves this buffer into its node
    /// rather than copying the payload; null once moved.
    node: ?[]u8,
    data_offset: u32,
};

/// One running initializer's locals, indexed by LIR local id. Frames are
/// reused by later initializers; `written` names the slots to clear when the
/// frame is released.
const InitializerFrame = struct {
    slots: []?*SymbolicValue,
    written: std.ArrayList(lir.LIR.LocalId),
};

/// A stored image, by its content digest: images with equal digests hold
/// equal blocks at equal layouts, so they freeze to one block.
const ImageBlockKey = [32]u8;

/// The layouts images are stored at: each stored type's layout at the
/// 64-bit width every image is written at, committed from the type alone
/// through the shared layout graph (design.md "Stored Images"). A reader
/// whose own layout of a value differs from its image's reads the image's
/// bytes through these layouts and re-encodes them at its own.
const ImageLayouts = struct {
    allocator: Allocator,
    store: layout.Store,
    memo: std.AutoHashMapUnmanaged(Key, Committed) = .empty,

    const Key = struct { types: usize, ty: check.ConstStore.ConstTypeId };
    const Committed = struct { idx: layout.Idx, digest: ?layout.GraphDigest };
    const TypeStore = check.ConstStore.ConstTypeStore;

    fn init(allocator: Allocator) Allocator.Error!ImageLayouts {
        return .{ .allocator = allocator, .store = try layout.Store.init(allocator, .u64) };
    }

    fn deinit(self: *ImageLayouts) void {
        self.memo.deinit(self.allocator);
        self.store.deinit();
    }

    /// The stored type `ty` of `types` past every alias: an alias is its
    /// backing.
    fn unaliased(types: *const TypeStore, start: check.ConstStore.ConstTypeId) check.ConstStore.ConstTypeId {
        var ty = start;
        while (true) switch (types.get(ty)) {
            .named => |named| {
                if (named.kind != .alias) return ty;
                ty = (named.backing.get() orelse staticDataInvariant("a stored alias has no backing type")).ty;
            },
            .primitive, .record, .tuple, .tag_union, .list, .box, .func, .erased, .zst => return ty,
        };
    }

    /// The layout image bytes of a value of stored type `ty` of `types` are
    /// at.
    fn layoutOf(self: *ImageLayouts, types: *const TypeStore, start: check.ConstStore.ConstTypeId) Allocator.Error!layout.Idx {
        const ty = unaliased(types, start);
        const key: Key = .{ .types = @intFromPtr(types), .ty = ty };
        if (self.memo.get(key)) |committed| return committed.idx;
        if (try self.directLayout(types, ty)) |idx| return idx;

        var graph = layout.Graph{};
        defer graph.deinit(self.allocator);
        var nodes: collections.DenseMapUnmanaged(check.ConstStore.ConstTypeId, layout.GraphNodeId) = .empty;
        defer nodes.deinit(self.allocator);
        var order: std.ArrayList(check.ConstStore.ConstTypeId) = .empty;
        defer order.deinit(self.allocator);
        const root = try self.input(types, &graph, &nodes, &order, ty);
        var cursor: usize = 0;
        while (cursor < order.items.len) : (cursor += 1) {
            const node_ty = order.items[cursor];
            graph.setNode(nodes.get(node_ty).?, try self.nodeContent(types, &graph, &nodes, &order, node_ty));
        }
        var commit = try self.store.commitGraph(&graph, root);
        defer commit.deinit(self.allocator);
        if (layout.graphInputCommitted(root)) |idx| return idx;
        var it = nodes.iterator();
        while (it.next()) |entry| {
            const index = @backingInt(entry.value_ptr.*);
            try self.memo.put(self.allocator, .{ .types = key.types, .ty = entry.key_ptr.* }, .{
                .idx = commit.value_layouts[index],
                .digest = if (commit.digests.len > index) commit.digests[index] else null,
            });
        }
        return self.memo.get(key).?.idx;
    }

    /// A layout that needs no graph node. A function slot is an erased
    /// callable: an image's type can name a function its value never holds
    /// (an empty list of functions, a tag of a union with a function
    /// payload), and `Box(function)` is the function's erased callable, as
    /// every strategy lays it out.
    fn directLayout(self: *ImageLayouts, types: *const TypeStore, ty: check.ConstStore.ConstTypeId) Allocator.Error!?layout.Idx {
        return switch (types.get(ty)) {
            .func, .erased => try self.store.insertErasedCallable(),
            .box => |payload| switch (types.get(unaliased(types, payload))) {
                .func, .erased => try self.store.insertErasedCallable(),
                .primitive, .named, .record, .tuple, .tag_union, .list, .box, .zst => null,
            },
            .primitive => |primitive| switch (primitive) {
                inline .bool, .str, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => |tag| @field(layout.Idx, @tagName(tag)),
            },
            .zst => .zst,
            .record => |range| if (range.len == 0) .zst else null,
            .tuple, .tag_union, .list, .named => null,
        };
    }

    fn input(
        self: *ImageLayouts,
        types: *const TypeStore,
        graph: *layout.Graph,
        nodes: *collections.DenseMapUnmanaged(check.ConstStore.ConstTypeId, layout.GraphNodeId),
        order: *std.ArrayList(check.ConstStore.ConstTypeId),
        start: check.ConstStore.ConstTypeId,
    ) Allocator.Error!layout.GraphInput {
        const ty = unaliased(types, start);
        if (nodes.get(ty)) |node| return layout.localGraphInput(node);
        if (self.memo.get(.{ .types = @intFromPtr(types), .ty = ty })) |committed| {
            if (committed.digest) |digest| {
                const node = try graph.addCommitted(self.allocator, committed.idx, digest);
                try nodes.put(self.allocator, ty, node);
                return layout.localGraphInput(node);
            }
            return layout.committedGraphInput(committed.idx);
        }
        if (try self.directLayout(types, ty)) |idx| return layout.committedGraphInput(idx);
        const node = try graph.reserveNode(self.allocator);
        try nodes.put(self.allocator, ty, node);
        try order.append(self.allocator, ty);
        return layout.localGraphInput(node);
    }

    fn nodeContent(
        self: *ImageLayouts,
        types: *const TypeStore,
        graph: *layout.Graph,
        nodes: *collections.DenseMapUnmanaged(check.ConstStore.ConstTypeId, layout.GraphNodeId),
        order: *std.ArrayList(check.ConstStore.ConstTypeId),
        ty: check.ConstStore.ConstTypeId,
    ) Allocator.Error!layout.GraphNode {
        const a = self.allocator;
        switch (types.get(ty)) {
            .list => |elem| return .{ .list = try self.input(types, graph, nodes, order, elem) },
            .box => |payload| return .{ .box = try self.input(types, graph, nodes, order, payload) },
            .tuple => |range| {
                const items = types.typeSpan(range);
                const fields = try a.alloc(layout.GraphField, items.len);
                defer a.free(fields);
                for (items, fields, 0..) |item, *field, index| field.* = .{ .index = @intCast(index), .child = try self.input(types, graph, nodes, order, item) };
                return .{ .struct_ = try graph.appendFields(a, fields) };
            },
            .record => |range| {
                const record_fields = types.fieldSpan(range);
                const fields = try a.alloc(layout.GraphField, record_fields.len);
                defer a.free(fields);
                for (record_fields, fields, 0..) |record_field, *field, index| field.* = .{ .index = @intCast(index), .child = try self.input(types, graph, nodes, order, record_field.ty) };
                return .{ .struct_ = try graph.appendFields(a, fields) };
            },
            .tag_union => |range| {
                const tags = types.tagSpan(range);
                const refs = try a.alloc(layout.GraphInput, tags.len);
                defer a.free(refs);
                for (tags, refs) |tag, *ref| {
                    const payloads = types.typeSpan(tag.payloads);
                    ref.* = switch (payloads.len) {
                        0 => layout.committedGraphInput(.zst),
                        1 => try self.input(types, graph, nodes, order, payloads[0]),
                        // A tag with several payloads stores their tuple.
                        else => tuple: {
                            const fields = try a.alloc(layout.GraphField, payloads.len);
                            defer a.free(fields);
                            for (payloads, fields, 0..) |payload, *field, index| field.* = .{ .index = @intCast(index), .child = try self.input(types, graph, nodes, order, payload) };
                            const node = try graph.reserveNode(a);
                            graph.setNode(node, .{ .struct_ = try graph.appendFields(a, fields) });
                            break :tuple layout.localGraphInput(node);
                        },
                    };
                }
                return .{ .tag_union = try graph.appendRefs(a, refs) };
            },
            .named => |named| {
                const backing = (named.backing.get() orelse staticDataInvariant("an image's opaque type has no backing")).ty;
                const declared = types.declaredFieldSpan(named.declared_order);
                if (declared.len == 0) return .{ .nominal = try self.input(types, graph, nodes, order, backing) };
                // A nominal record with padding lays its fields out in
                // declaration order: its named fields by their index in the
                // record, then each padding entry after them.
                const record_fields = switch (types.get(unaliased(types, backing))) {
                    .record => |range| types.fieldSpan(range),
                    .primitive, .named, .tuple, .tag_union, .list, .box, .func, .erased, .zst => staticDataInvariant("a declared field order belongs to a type whose backing is no record"),
                };
                const fields = try a.alloc(layout.GraphField, declared.len);
                defer a.free(fields);
                var padding_index: u32 = @intCast(record_fields.len);
                for (declared, fields) |entry, *field| field.* = switch (entry) {
                    .named => |name| named_field: {
                        const index = for (record_fields, 0..) |record_field, index| {
                            if (record_field.name == name) break index;
                        } else staticDataInvariant("a declared field order names no field of its record");
                        break :named_field .{ .index = @intCast(index), .child = try self.input(types, graph, nodes, order, record_fields[index].ty) };
                    },
                    .padding => |padding| padding_field: {
                        defer padding_index += 1;
                        break :padding_field .{ .index = padding_index, .child = try self.input(types, graph, nodes, order, padding), .is_padding = true };
                    },
                };
                const node = try graph.reserveNode(a);
                graph.setNode(node, .{ .struct_ = graph.declaredOrder(try graph.appendFields(a, fields)) });
                return .{ .nominal = layout.localGraphInput(node) };
            },
            .primitive, .zst, .func, .erased => unreachable, // `directLayout` answers these
        }
    }
};

/// A stored node frozen through a plan at a layout, in one `ConstStore`.
const StoredValueKey = struct {
    store: usize,
    node: u32,
    plan: u32,
    layout_idx: u32,

    fn of(store_: *const Checked.ConstStore, request: StaticInitializerMachine.StoredRequest) StoredValueKey {
        return .{
            .store = @intFromPtr(store_),
            .node = @backingInt(request.node),
            .plan = @backingInt(request.plan),
            .layout_idx = @backingInt(request.layout_idx),
        };
    }
};

const StaticInitializerMachine = struct {
    arena: std.heap.ArenaAllocator,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    /// The checked modules whose `ConstStore`s stored static values name.
    modules: ModuleViews,
    /// The value frozen from each stored node that owns an allocation
    /// (`sharesStored`) through a plan at a layout, which every reader of
    /// that node there shares, so the allocation is frozen once. Every other
    /// stored value lives in the value that holds it, and is written again
    /// for each holder.
    stored_values: std.AutoHashMapUnmanaged(StoredValueKey, *SymbolicValue),
    target_usize: @import("base").target.TargetUsize,
    word_size: u32,
    allocations: std.ArrayList(*SymbolicAllocation),
    static_roots: []?*SymbolicValue,
    static_active: []bool,
    frozen_roots: collections.OptionalIndexColumn(StaticDataSymbolId),
    /// The stored images static values point into, each once: a block
    /// becomes one node, its pointer words relocated by the node's address.
    image_blocks: std.ArrayList(check.ConstStore.ConstImageView) = .empty,
    image_block_index: std.AutoHashMapUnmanaged(ImageBlockKey, u32) = .empty,
    /// Content digests of this program's layouts, which say whether a read
    /// of an image is at the image's own layout. Its tables live in the
    /// machine's arena.
    layout_digests: ?layout.Digests = null,
    /// The layouts images are stored at, for reads that re-encode an image
    /// at another layout. Its tables live in the machine's arena.
    image_layouts: ?ImageLayouts = null,
    /// The value frozen from each part of an image that owns an allocation,
    /// which every reader of that part shares.
    image_parts: std.AutoHashMapUnmanaged(StaticInitializerMachine.ImagePartKey, *SymbolicValue) = .empty,
    file_backings: std.AutoHashMapUnmanaged([32]u8, SymbolicAllocationId) = .empty,
    string_backings: std.AutoHashMapUnmanaged(@import("base").StringLiteral.Idx, SymbolicAllocationId),
    output_backings: ?@import("base").StringLiteral.OutputBackings = null,
    /// Frames for initializers that are running, followed by released frames
    /// kept for reuse. An initializer reading a static value evaluates that
    /// value's initializer in the next frame.
    frames: std.ArrayList(*InitializerFrame),
    frame_depth: usize,

    fn init(
        child_allocator: Allocator,
        lowered: *const lir.CheckedPipeline.LoweredProgram,
        modules: ModuleViews,
        target_usize: @import("base").target.TargetUsize,
    ) Allocator.Error!StaticInitializerMachine {
        var arena = std.heap.ArenaAllocator.init(child_allocator);
        errdefer arena.deinit();
        const arena_allocator = arena.allocator();
        const static_count = lowered.lir_result.static_data_values.items.len;
        const static_roots = try arena_allocator.alloc(?*SymbolicValue, static_count);
        @memset(static_roots, null);
        const static_active = try arena_allocator.alloc(bool, static_count);
        @memset(static_active, false);
        var frozen_roots = try collections.OptionalIndexColumn(StaticDataSymbolId).initFilled(arena_allocator, static_count);
        if (lowered.frozen_static_data) |frozen| {
            for (frozen.exports, 0..) |item, index| {
                if (item.value_id) |id| {
                    const raw = @backingInt(id);
                    if (raw >= static_count or frozen_roots.isPresent(raw)) staticDataInvariant("frozen static slot identity is missing or duplicated");
                    frozen_roots.set(raw, @fromBackingInt(@as(u32, @intCast(index))));
                }
            }
        }
        return .{
            .arena = arena,
            .lowered = lowered,
            .modules = modules,
            .stored_values = .empty,
            .target_usize = target_usize,
            .word_size = target_usize.size(),
            .allocations = .empty,
            .static_roots = static_roots,
            .static_active = static_active,
            .frozen_roots = frozen_roots,
            .string_backings = .empty,
            .frames = .empty,
            .frame_depth = 0,
        };
    }

    fn deinit(self: *StaticInitializerMachine) void {
        for (self.allocations.items) |allocation| {
            if (allocation.node) |node| self.arena.child_allocator.free(node);
        }
        self.arena.deinit();
    }

    fn allocator(self: *StaticInitializerMachine) Allocator {
        return self.arena.allocator();
    }

    fn store(self: *const StaticInitializerMachine) *const lir.LirStore {
        return &self.lowered.lir_result.store;
    }

    fn layouts(self: *const StaticInitializerMachine) *const layout.Store {
        return &self.lowered.lir_result.layouts;
    }

    fn layoutValue(self: *const StaticInitializerMachine, layout_idx: layout.Idx) layout.Layout {
        return self.layouts().getLayout(layout_idx);
    }

    fn newValue(self: *StaticInitializerMachine, layout_idx: layout.Idx) Allocator.Error!*SymbolicValue {
        const value = try self.allocator().create(SymbolicValue);
        const bytes = try self.allocator().alloc(u8, self.layouts().layoutSize(self.layoutValue(layout_idx)));
        @memset(bytes, 0);
        value.* = .{
            .layout_idx = layout_idx,
            .bytes = bytes,
            .relocations = .empty,
        };
        return value;
    }

    fn cloneValueAs(
        self: *StaticInitializerMachine,
        source: *const SymbolicValue,
        layout_idx: layout.Idx,
    ) Allocator.Error!*SymbolicValue {
        const result = try self.newValue(layout_idx);
        if (result.bytes.len != source.bytes.len) {
            const target_layout = self.layoutValue(layout_idx);
            if (target_layout.tag == .box_of_zst) return result;
            const source_layout = self.layoutValue(source.layout_idx);
            invariant(
                "static data invariant violated: static initializer explicit reinterpret changed target byte size from layout {d} ({s}, {d} bytes) to layout {d} ({s}, {d} bytes)",
                .{
                    @backingInt(source.layout_idx),
                    @tagName(source_layout.tag),
                    source.bytes.len,
                    @backingInt(layout_idx),
                    @tagName(target_layout.tag),
                    result.bytes.len,
                },
            );
        }
        @memcpy(result.bytes, source.bytes);
        try result.relocations.appendSlice(self.allocator(), source.relocations.items);
        return result;
    }

    fn local(locals: []const ?*SymbolicValue, id: lir.LIR.LocalId) *SymbolicValue {
        return locals[@backingInt(id)] orelse
            staticDataInvariant("static initializer read an uninitialized local");
    }

    fn setLocal(
        self: *StaticInitializerMachine,
        frame: *InitializerFrame,
        id: lir.LIR.LocalId,
        value: *SymbolicValue,
    ) Allocator.Error!void {
        const slot = &frame.slots[@backingInt(id)];
        if (slot.* == null) try frame.written.append(self.allocator(), id);
        slot.* = value;
    }

    fn pushFrame(self: *StaticInitializerMachine) Allocator.Error!*InitializerFrame {
        if (self.frame_depth == self.frames.items.len) {
            const frame = try self.allocator().create(InitializerFrame);
            const slots = try self.allocator().alloc(?*SymbolicValue, self.store().localCount());
            @memset(slots, null);
            frame.* = .{ .slots = slots, .written = .empty };
            try self.frames.append(self.allocator(), frame);
        }
        const frame = self.frames.items[self.frame_depth];
        self.frame_depth += 1;
        return frame;
    }

    fn popFrame(self: *StaticInitializerMachine) void {
        self.frame_depth -= 1;
        const frame = self.frames.items[self.frame_depth];
        for (frame.written.items) |id| frame.slots[@backingInt(id)] = null;
        frame.written.clearRetainingCapacity();
    }

    /// A static value, evaluating first every static value its initializer
    /// reads, and theirs, from an explicit stack.
    fn evaluateStatic(self: *StaticInitializerMachine, root: lir.LIR.StaticDataId) MaterializationError!*SymbolicValue {
        if (try self.readyStatic(root)) |value| return value;
        var pending: std.ArrayList(PendingStatic) = .empty;
        defer pending.deinit(self.allocator());
        errdefer for (pending.items) |frame| {
            self.static_active[@backingInt(frame.id)] = false;
        };
        self.static_active[@backingInt(root)] = true;
        try pending.append(self.allocator(), .{ .id = root });
        while (pending.items.len != 0) {
            const frame = &pending.items[pending.items.len - 1];
            const id = frame.id;
            const raw = @backingInt(id);
            const definition = self.lowered.lir_result.static_data_values.items[raw];
            if (definition.parts) |parts| {
                if (parts.kind == .box and self.static_roots[raw] == null) {
                    // The box's value is its allocation's address, which its
                    // payload can hold: a function a recursive value holds
                    // captures the box holding that value.
                    const reserved = try self.reserveBox(definition.layout_idx);
                    frame.box_payload = reserved.payload;
                    self.static_roots[raw] = reserved.value;
                }
                const dependency = while (frame.ready_children < parts.children.len) : (frame.ready_children += 1) {
                    countWork(&work_counts.static_dependency_checks);
                    const child = parts.children[frame.ready_children];
                    if (try self.readyStatic(child) == null) break child;
                } else null;
                if (dependency) |child| {
                    self.static_active[@backingInt(child)] = true;
                    try pending.append(self.allocator(), .{ .id = child });
                    continue;
                }
                const values = try self.allocator().alloc(*SymbolicValue, parts.children.len);
                for (parts.children, values) |child, *value| value.* = self.static_roots[@backingInt(child)].?;
                self.static_roots[raw] = switch (parts.kind) {
                    .word => |word| blk: {
                        const value = try self.newValue(definition.layout_idx);
                        self.writeTargetWord(value.bytes, 0, word);
                        break :blk value;
                    },
                    .callable => |function| try self.freezeCallable(function.proc, if (values.len == 0) null else values[0], function.on_drop, definition.layout_idx),
                    .box => blk: {
                        if (frame.box_payload) |payload| try self.copyInto(payload, 0, values[0], @intCast(payload.bytes.len));
                        break :blk self.static_roots[raw].?;
                    },
                    .product, .list, .tag => try self.assembleStored(definition.layout_idx, switch (parts.kind) {
                        .product => .product,
                        .list => |capacity| .{ .list = .{
                            .elem_layout = self.layouts().builtinListAbi(definition.layout_idx).elem_layout_idx orelse .zst,
                            .capacity = capacity,
                        } },
                        .tag => |variant| .{ .tag = .{ .variant = variant, .payload_layout = self.tagPayloadLayout(definition.layout_idx, variant) } },
                        .word, .callable, .box => unreachable, // the outer switch handles these constructions separately
                    }, values),
                };
                self.static_active[raw] = false;
                _ = pending.pop();
                continue;
            }
            const initializer = definition.initializer.get() orelse
                staticDataInvariant("static value has neither frozen data nor an initializer");
            if (try self.unevaluatedStaticRead(initializer, &frame.next_stmt)) |dependency| {
                if (self.static_active[@backingInt(dependency)]) staticDataInvariant("static initializer data dependency graph contained a cycle");
                self.static_active[@backingInt(dependency)] = true;
                try pending.append(self.allocator(), .{ .id = dependency });
                continue;
            }
            self.static_roots[raw] = try self.evaluateProc(initializer);
            self.static_active[raw] = false;
            _ = pending.pop();
        }
        return self.static_roots[@backingInt(root)].?;
    }

    /// A static value that needs no initializer run: already evaluated, or
    /// read from frozen data. Null when its initializer must run.
    fn readyStatic(self: *StaticInitializerMachine, id: lir.LIR.StaticDataId) MaterializationError!?*SymbolicValue {
        const raw = @backingInt(id);
        if (raw >= self.static_roots.len) staticDataInvariant("static initializer referenced an unknown static data value");
        if (self.static_roots[raw]) |root| return root;
        const value = self.lowered.lir_result.static_data_values.items[raw];
        if (value.stored) |stored| {
            const root = try self.freezeStored(stored, value.layout_idx);
            self.static_roots[raw] = root;
            return root;
        }
        if (value.callable.get()) |procedure| {
            const root = try self.freezeCallable(procedure, null, .none, value.layout_idx);
            self.static_roots[raw] = root;
            return root;
        }
        if (self.frozen_roots.get(raw)) |symbol| {
            const root = try self.readFrozenValue(symbol, self.lowered.lir_result.static_data_values.items[raw].layout_idx);
            self.static_roots[raw] = root;
            return root;
        }
        if (self.static_active[raw]) staticDataInvariant("static initializer data dependency graph contained a cycle");
        if (self.lowered.lir_result.static_data_values.items[raw].compile_time_root != null) {
            staticDataInvariant("compile-time value slot requires its completed evaluation payload");
        }
        return null;
    }

    /// A static value whose evaluation is waiting on the values it reads.
    /// Values once ready stay ready, so each frame records how far its
    /// readiness checks got and the next check resumes there.
    const PendingStatic = struct {
        id: lir.LIR.StaticDataId,
        /// How many leading parts children are ready.
        ready_children: usize = 0,
        /// The payload of a box whose allocation is reserved.
        box_payload: ?*SymbolicValue = null,
        /// The initializer statement the next check starts at; none for the
        /// start of its body.
        next_stmt: ?lir.LIR.CFStmtId = null,
    };

    /// The first static value an initializer reads, from `next_stmt` on,
    /// whose own initializer has not run yet. Leaves `next_stmt` at the
    /// statement that reads it.
    fn unevaluatedStaticRead(
        self: *StaticInitializerMachine,
        proc_id: lir.LIR.LirProcSpecId,
        next_stmt: *?lir.LIR.CFStmtId,
    ) MaterializationError!?lir.LIR.StaticDataId {
        var current = next_stmt.* orelse
            self.store().getProcSpecImmediate(proc_id).body.get() orelse staticDataInvariant("static initializer procedure had no body");
        defer next_stmt.* = current;
        while (true) {
            countWork(&work_counts.static_dependency_checks);
            current = switch (self.store().getCFStmt(current)) {
                .assign_literal => |assign| blk: {
                    switch (assign.value) {
                        .static_data => |dependency| if (self.static_roots[@backingInt(dependency.id)] == null and
                            !self.frozen_roots.isPresent(@backingInt(dependency.id)))
                        {
                            if (try self.readyStatic(dependency.id) == null) return dependency.id;
                        },
                        .i64_literal, .i128_literal, .f64_literal, .f32_literal, .dec_literal, .str_literal, .bytes_literal, .proc_ref => {},
                    }
                    break :blk assign.next;
                },
                .assign_ref => |assign| assign.next,
                .assign_packed_erased_fn => |assign| assign.next,
                .assign_low_level => |assign| assign.next,
                .assign_list => |assign| assign.next,
                .assign_struct => |assign| assign.next,
                .assign_tag => |assign| assign.next,
                .set_local => |assign| assign.next,
                inline .incref, .decref, .decref_if_initialized, .free => |arc| arc.next,
                .ret,
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .store_struct,
                .store_tag,
                .dyn,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .crash,
                => return null,
            };
        }
    }

    /// The `ConstStore` of the checked module `module`, which the lowering
    /// input holds.
    fn constStoreOf(self: *const StaticInitializerMachine, module: Checked.ModuleId) *const Checked.ConstStore {
        const root = self.modules.root orelse staticDataInvariant("stored static data had no root checked module");
        const program: lir.CheckedPipeline.CheckedModuleSet = .{ .root = root, .imports = self.modules.imports };
        const view = program.moduleByKey(module) orelse
            staticDataInvariant("stored static data named a checked module outside the lowering input");
        return view.const_store;
    }

    /// The value of a stored node frozen at `value_layout`
    /// (`lir.Program.StoredStaticValue`). Its nodes are data alone, so every
    /// one has one representation at a layout, which this writes through the
    /// const plan of its type: what the type's constructions build, which
    /// is what `ConstStore` recorded from an evaluated value through that
    /// plan. Each node is written straight into the bytes of the value that
    /// holds it: its own value's, or the allocation's of the list or box it
    /// is in. Nodes wait on an explicit stack, so nesting never becomes
    /// native call depth.
    fn freezeStored(self: *StaticInitializerMachine, stored: lir.Program.StoredStaticValue, value_layout: layout.Idx) MaterializationError!*SymbolicValue {
        const store_ = self.constStoreOf(stored.module);
        // A 64-bit target reads an image as it is stored when it reads it at
        // the image's own layout. A read at another layout (a 32-bit
        // target's, or a tag row an LSS row join widened) re-encodes the
        // image through the read's plan.
        if (store_.imageOf(stored.node)) |image| {
            if (try self.canFreezeBlock(store_.image(image), value_layout)) return try self.freezeImage(store_, image, value_layout);
            return try self.reencodeImage(stored.module, store_, image, stored.plan, value_layout);
        }
        const root = try self.newValue(value_layout);
        var pending: std.ArrayList(StoredWrite) = .empty;
        defer pending.deinit(self.allocator());
        try pending.append(self.allocator(), .{ .dest = root, .offset = 0, .request = .{ .node = stored.node, .plan = stored.plan, .layout_idx = value_layout } });
        while (pending.pop()) |write| try self.writeStored(&pending, stored.module, store_, write);
        return root;
    }

    /// The value of stored image `image_id` at `value_layout`, the layout of
    /// the type it was stored at: its root's bytes, whose pointer words
    /// point into the image's block, which is one node of its own.
    fn freezeImage(self: *StaticInitializerMachine, store_: *const Checked.ConstStore, image_id: check.ConstStore.ConstImageId, value_layout: layout.Idx) MaterializationError!*SymbolicValue {
        const image = store_.image(image_id);
        if (self.layouts().layoutSize(self.layoutValue(value_layout)) != image.root_size) staticDataInvariant("a stored image's root differs in size from its layout");
        const entry = try self.image_block_index.getOrPut(self.allocator(), image.digest);
        if (!entry.found_existing) {
            entry.value_ptr.* = @intCast(self.image_blocks.items.len);
            try self.image_blocks.append(self.allocator(), image);
        }
        const value = try self.allocator().create(SymbolicValue);
        value.* = .{
            .layout_idx = value_layout,
            .bytes = try self.allocator().dupe(u8, image.rootBytes()),
            .relocations = .empty,
        };
        for (image.pointers) |offset| {
            if (offset >= image.root_size) break;
            std.mem.writeInt(u64, value.bytes[offset..][0..8], 0, .little);
            try value.relocations.append(self.allocator(), .{
                .offset = offset,
                .target = .{ .image_block = entry.value_ptr.* },
                .addend = @intCast(std.mem.readInt(u64, image.bytes[offset..][0..8], .little)),
            });
        }
        return value;
    }

    /// Whether this program's layout `value_layout` is the layout whose
    /// content digest is `digest`.
    fn sameLayout(self: *StaticInitializerMachine, value_layout: layout.Idx, digest: [32]u8) Allocator.Error!bool {
        if (self.layout_digests == null) self.layout_digests = layout.Digests.init(self.allocator(), self.layouts());
        const own = try self.layout_digests.?.get(value_layout);
        return std.mem.eql(u8, &own, &digest);
    }

    /// An emitted block can stand alone only when no payload in it belongs
    /// to a shared file backing. Otherwise materialize its relocations through
    /// the same layout plan as a cross-width read.
    fn canFreezeBlock(self: *StaticInitializerMachine, image: check.ConstStore.ConstImageView, value_layout: layout.Idx) Allocator.Error!bool {
        return image.files.len == 0 and self.word_size == check.ConstStore.image_word_size and try self.sameLayout(value_layout, image.layout_digest);
    }

    fn fileBacking(self: *StaticInitializerMachine, digest: [32]u8, bytes: []const u8) Allocator.Error!SymbolicAllocationId {
        const entry = try self.file_backings.getOrPut(self.allocator(), digest);
        if (!entry.found_existing) {
            const backing = try self.addAllocation(.u8, bytes.len, self.word_size, false, null);
            @memcpy(backing.payload.bytes, bytes);
            entry.value_ptr.* = backing.id;
        }
        return entry.value_ptr.*;
    }

    /// One part of a stored image still to write: where its bytes go, at the
    /// reader's layout through the reader's plan, and where its bytes are in
    /// the image, at the image layout of the type it was stored at.
    const ImageWrite = struct {
        dest: *SymbolicValue,
        offset: u32,
        /// Block offset of the part's bytes.
        source: u32,
        /// The part's stored type and its image layout.
        ty: check.ConstStore.ConstTypeId,
        source_layout: layout.Idx,
        plan: lir.Program.ConstPlanId,
        layout_idx: layout.Idx,
    };

    /// A part of an image that owns an allocation, frozen through a plan at
    /// a layout, which every reader of that part shares.
    const ImagePartKey = struct {
        store: usize,
        image: u32,
        source: u32,
        plan: u32,
        layout_idx: u32,
    };

    /// The value of stored image `image_id` at `value_layout` through
    /// `plan`, a layout other than the image's own: a 32-bit target's, or a
    /// tag row an LSS row join widened past the stored one. The image's
    /// bytes are read at the layout its stored type has at the 64-bit width
    /// images are written at (`ImageLayouts`), and each part is written at
    /// the reader's layout of its own type, as `writeStored` writes nodes.
    fn reencodeImage(
        self: *StaticInitializerMachine,
        module: Checked.ModuleId,
        store_: *const Checked.ConstStore,
        image_id: check.ConstStore.ConstImageId,
        plan: lir.Program.ConstPlanId,
        value_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        const image = store_.image(image_id);
        const image_layouts = try self.imageLayouts();
        const source_layout = try image_layouts.layoutOf(&store_.type_store, image.root_type);
        if (builtin.mode == .debug) {
            const digest = try image_layouts.store.contentDigest(source_layout);
            if (!std.mem.eql(u8, &digest, &image.layout_digest)) staticDataInvariant("an image's stored type lays out differently from the layout it was written at");
        }
        const names = self.namesOf(module);
        const root = try self.newValue(value_layout);
        var pending: std.ArrayList(ImageWrite) = .empty;
        defer pending.deinit(self.allocator());
        try pending.append(self.allocator(), .{
            .dest = root,
            .offset = 0,
            .source = 0,
            .ty = image.root_type,
            .source_layout = source_layout,
            .plan = plan,
            .layout_idx = value_layout,
        });
        while (pending.pop()) |write| try self.writeImagePart(&pending, store_, image_id, image, names, write);
        return root;
    }

    fn imageLayouts(self: *StaticInitializerMachine) Allocator.Error!*ImageLayouts {
        if (self.image_layouts == null) self.image_layouts = try ImageLayouts.init(self.allocator());
        return &self.image_layouts.?;
    }

    fn namesOf(self: *const StaticInitializerMachine, module: Checked.ModuleId) *const check.CanonicalNames.CanonicalNameStore {
        const root = self.modules.root orelse staticDataInvariant("stored static data had no root checked module");
        const program: lir.CheckedPipeline.CheckedModuleSet = .{ .root = root, .imports = self.modules.imports };
        const view = program.moduleByKey(module) orelse
            staticDataInvariant("stored static data named a checked module outside the lowering input");
        return view.canonical_names;
    }

    fn imageWord(bytes: []const u8, offset: u32) u64 {
        return std.mem.readInt(u64, bytes[offset..][0..check.ConstStore.image_word_size], .little);
    }

    /// Write one part of an image into its destination, and push its parts
    /// to be written into theirs.
    fn writeImagePart(
        self: *StaticInitializerMachine,
        pending: *std.ArrayList(ImageWrite),
        store_: *const Checked.ConstStore,
        image_id: check.ConstStore.ConstImageId,
        image: check.ConstStore.ConstImageView,
        names: *const check.CanonicalNames.CanonicalNameStore,
        start: ImageWrite,
    ) MaterializationError!void {
        const a = self.allocator();
        const types = &store_.type_store;
        const image_layouts = &self.image_layouts.?;
        const source_store = &image_layouts.store;
        const plans = self.lowered.lir_result.const_plans.items;
        var write = start;
        // A named type shares its backing's layout on both sides.
        while (true) switch (types.get(write.ty)) {
            .named => |named| write.ty = (named.backing.get() orelse staticDataInvariant("an image's opaque type has no backing")).ty,
            .primitive, .record, .tuple, .tag_union, .list, .box, .func, .erased, .zst => break,
        };
        while (plans[@backingInt(write.plan)] == .named) write.plan = plans[@backingInt(write.plan)].named.backing;
        const value_layout = self.layoutValue(write.layout_idx);
        if (value_layout.tag == .zst) return;
        const size = self.layouts().layoutSize(value_layout);
        if (write.offset > write.dest.bytes.len or size > write.dest.bytes.len - write.offset) staticDataInvariant("a stored value was written past its destination");
        // A recursive type's back edge is a box the image layout inserted,
        // which holds the part's own bytes.
        var source = write.source;
        var source_layout = write.source_layout;
        if (source_store.getLayout(source_layout).tag == .box and types.get(write.ty) != .box) {
            source = @intCast(imageWord(image.bytes, source));
            source_layout = source_store.builtinBoxAbi(source_layout).elem_layout_idx orelse .zst;
        }
        const key: ImagePartKey = .{
            .store = @intFromPtr(store_),
            .image = @backingInt(image_id),
            .source = source,
            .plan = @backingInt(write.plan),
            .layout_idx = @backingInt(write.layout_idx),
        };
        if (self.image_parts.get(key)) |existing| return try self.copyInto(write.dest, write.offset, existing, size);
        switch (types.get(write.ty)) {
            .named => unreachable, // stepped past above
            .func, .erased => staticDataInvariant("an image's type holds a function"),
            .zst => {},
            .primitive => |primitive| switch (primitive) {
                .str => {
                    const bytes = image.strAt(source);
                    const capacity = image.strCapacityAt(source);
                    if (capacity < self.word_size * builtins.str.RocStr.word_count) {
                        if (capacity < bytes.len) staticDataInvariant("stored string capacity was below its length");
                        const descriptor = write.dest.bytes[write.offset..][0..size];
                        @memcpy(descriptor[0..bytes.len], bytes);
                        descriptor[size - 1] = builtins.str.RocStr.smallStrFlagByte(bytes.len);
                        return;
                    }
                    const digest = if (bytes.len == 0) null else image.fileAt(@intCast(@intFromPtr(bytes.ptr) - @intFromPtr(image.bytes.ptr)), bytes.len);
                    const value = try self.rememberImagePart(key, try self.storedStrWithFile(bytes, capacity, write.layout_idx, digest));
                    try self.copyInto(write.dest, write.offset, value, size);
                },
                // A number is the same bytes at every width.
                .bool, .u8, .i8, .u16, .i16, .u32, .i32, .u64, .i64, .u128, .i128, .f32, .f64, .dec, .u8x16, .i8x16, .u16x8, .i16x8, .u32x4, .i32x4, .u64x2, .i64x2 => {
                    if (size != source_store.layoutSize(source_store.getLayout(source_layout))) staticDataInvariant("an image's number differs in size from its reader's");
                    @memcpy(write.dest.bytes[write.offset..][0..size], image.bytes[source..][0..size]);
                },
            },
            .list => |elem_ty| {
                const elem_plan = switch (plans[@backingInt(write.plan)]) {
                    .list => |elem| elem,
                    .pending, .layout_only, .zst, .scalar, .str, .box, .tuple, .record, .tag_union, .named, .fn_value, .erased_fn, .boxy_fn => staticDataInvariant("stored list had a non-list const plan"),
                };
                const word = check.ConstStore.image_word_size;
                const len: usize = @intCast(imageWord(image.bytes, source + word));
                const source_abi = source_store.builtinListAbi(source_layout);
                const capacity = builtins.list.RocList.decodeCapacityForWidth(imageWord(image.bytes, source + 2 * word));
                const descriptor = try self.storedListValue(write.layout_idx, len, capacity, null);
                const abi = self.layouts().builtinListAbi(write.layout_idx);
                if (len != 0 and abi.elem_size != 0) {
                    const elem_layout = abi.elem_layout_idx orelse staticDataInvariant("non-ZST stored list had no element layout");
                    const source_elem = source_abi.elem_layout_idx orelse staticDataInvariant("non-ZST image list had no element layout");
                    const items: u32 = @intCast(imageWord(image.bytes, source));
                    if (source_abi.elem_size == 1 and abi.elem_size == 1) {
                        if (image.fileAt(items, len)) |file| {
                            const backing = try self.fileBacking(file.bytes, image.bytes[items..][0..len]);
                            try descriptor.relocations.append(a, .{ .offset = 0, .target = .{ .allocation = backing } });
                            return try self.copyInto(write.dest, write.offset, try self.rememberImagePart(key, descriptor), size);
                        }
                    }
                    const allocation = try self.addAllocation(
                        elem_layout,
                        @as(usize, abi.elem_size) * len,
                        abi.elem_alignment,
                        abi.contains_refcounted,
                        if (abi.contains_refcounted) len else null,
                    );
                    try descriptor.relocations.append(a, .{ .offset = 0, .target = .{ .allocation = allocation.id } });
                    try pending.ensureUnusedCapacity(a, len);
                    var index = len;
                    while (index > 0) {
                        index -= 1;
                        pending.appendAssumeCapacity(.{
                            .dest = allocation.payload,
                            .offset = @intCast(index * abi.elem_size),
                            .source = items + @as(u32, @intCast(index * source_abi.elem_size)),
                            .ty = elem_ty,
                            .source_layout = source_elem,
                            .plan = elem_plan,
                            .layout_idx = elem_layout,
                        });
                    }
                }
                try self.copyInto(write.dest, write.offset, try self.rememberImagePart(key, descriptor), size);
            },
            .box => |payload_ty| {
                const payload_plan = switch (plans[@backingInt(write.plan)]) {
                    .box => |boxed| boxed,
                    .pending, .layout_only, .zst, .scalar, .str, .list, .tuple, .record, .tag_union, .named, .fn_value, .erased_fn, .boxy_fn => staticDataInvariant("stored box had a non-box const plan"),
                };
                if (value_layout.tag == .box_of_zst) {
                    _ = try self.rememberImagePart(key, try self.newValue(write.layout_idx));
                    return;
                }
                const abi = self.layouts().builtinBoxAbi(write.layout_idx);
                const payload_layout = abi.elem_layout_idx orelse layout.Idx.zst;
                const allocation = try self.addAllocation(payload_layout, abi.elem_size, abi.elem_alignment, abi.contains_refcounted, null);
                const value = try self.rememberImagePart(key, try self.pointerValue(write.layout_idx, allocation.id, 0));
                try self.copyInto(write.dest, write.offset, value, size);
                const source_payload = source_store.builtinBoxAbi(source_layout).elem_layout_idx orelse layout.Idx.zst;
                try pending.append(a, .{
                    .dest = allocation.payload,
                    .offset = 0,
                    .source = @intCast(imageWord(image.bytes, source)),
                    .ty = payload_ty,
                    .source_layout = source_payload,
                    .plan = payload_plan,
                    .layout_idx = payload_layout,
                });
            },
            .tuple, .record => {
                const item_plans = switch (plans[@backingInt(write.plan)]) {
                    .tuple, .record => |item_plans| item_plans,
                    .pending, .layout_only, .zst, .scalar, .str, .list, .box, .tag_union, .named, .fn_value, .erased_fn, .boxy_fn => staticDataInvariant("stored product had a non-product const plan"),
                };
                const item_types = try self.productTypes(types, write.ty);
                if (item_plans.len != item_types.len) staticDataInvariant("stored product arity differed from its const plan");
                const base = try self.imageBase(write, key, size);
                try self.pushImageFields(pending, base, source, source_layout, item_types, item_plans);
            },
            .tag_union => |range| {
                const variants = switch (plans[@backingInt(write.plan)]) {
                    .tag_union => |variants| variants,
                    .pending, .layout_only, .zst, .scalar, .str, .list, .box, .tuple, .record, .named, .fn_value, .erased_fn, .boxy_fn => staticDataInvariant("stored tag had a non-tag-union const plan"),
                };
                const tags = types.tagSpan(range);
                const source_value = source_store.getLayout(source_layout);
                const index: u32 = switch (source_value.tag) {
                    .tag_union => source_store.getTagUnionData(source_value.getTagUnion().idx).readDiscriminant(image.bytes.ptr + source, .u64),
                    // A union of one tag stores its payload alone.
                    .hole, .dynamic, .scalar, .box, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .ptr, .zst => 0,
                };
                if (index >= tags.len) staticDataInvariant("an image's discriminant names no tag of its type");
                const tag = tags[index];
                const tag_name = names.tagLabelText(tag.name);
                const variant = for (variants) |candidate| {
                    if (std.mem.eql(u8, candidate.name, tag_name)) break candidate;
                } else staticDataInvariant("stored tag named a variant its const plan lacks");
                const payload_types = types.typeSpan(tag.payloads);
                if (variant.payloads.len != payload_types.len) staticDataInvariant("stored tag payload count differed from its const plan");
                const payload_layout = self.tagPayloadLayout(write.layout_idx, variant.discriminant);
                const base = try self.imageBase(write, key, size);
                const base_layout = self.layoutValue(base.layout_idx);
                if (base_layout.tag == .tag_union) {
                    const tag_data = self.layouts().getTagUnionData(base_layout.getTagUnion().idx);
                    tag_data.writeDiscriminant(base.dest.bytes.ptr + base.offset, variant.discriminant, self.target_usize);
                } else if (variant.discriminant != 0 and self.layouts().layoutSize(base_layout) == 0) {
                    staticDataInvariant("nonzero stored tag discriminant had a ZST layout");
                }
                const payload_base = self.layoutValue(payload_layout);
                if (payload_types.len == 0 or self.layouts().layoutSize(payload_base) == 0) return;
                const source_payload: layout.Idx = switch (source_value.tag) {
                    .tag_union => source_store.getTagUnionVariants(source_store.getTagUnionData(source_value.getTagUnion().idx)).get(index).payload_layout,
                    .hole, .dynamic, .scalar, .box, .box_of_zst, .list, .list_of_zst, .struct_, .closure, .erased_callable, .ptr, .zst => source_layout,
                };
                if (payload_types.len == 1) {
                    return try pending.append(a, .{
                        .dest = base.dest,
                        .offset = base.offset,
                        .source = source,
                        .ty = payload_types[0],
                        .source_layout = source_payload,
                        .plan = variant.payloads[0],
                        .layout_idx = payload_layout,
                    });
                }
                if (payload_base.tag != .struct_) staticDataInvariant("multi-payload stored tag did not use a struct payload layout");
                try self.pushImageFields(pending, .{ .dest = base.dest, .offset = base.offset, .layout_idx = payload_layout }, source, source_payload, payload_types, variant.payloads);
            },
        }
    }

    /// The stored types of the components of product `ty`, by index.
    fn productTypes(self: *StaticInitializerMachine, types: *const check.ConstStore.ConstTypeStore, ty: check.ConstStore.ConstTypeId) Allocator.Error![]const check.ConstStore.ConstTypeId {
        return switch (types.get(ty)) {
            .tuple => |range| types.typeSpan(range),
            .record => |range| record: {
                const fields = types.fieldSpan(range);
                const items = try self.allocator().alloc(check.ConstStore.ConstTypeId, fields.len);
                for (fields, items) |field, *item| item.* = field.ty;
                break :record items;
            },
            .primitive, .named, .tag_union, .list, .box, .func, .erased, .zst => staticDataInvariant("a stored product's type is no product"),
        };
    }

    fn rememberImagePart(self: *StaticInitializerMachine, key: ImagePartKey, value: *SymbolicValue) Allocator.Error!*SymbolicValue {
        try self.image_parts.put(self.allocator(), key, value);
        return value;
    }

    /// Where the bytes of an image's product or tag go at the reader's
    /// layout: behind a recursive type's box, in an allocation of its own.
    fn imageBase(self: *StaticInitializerMachine, write: ImageWrite, key: ImagePartKey, size: u32) MaterializationError!StoredBase {
        if (self.layoutValue(write.layout_idx).tag != .box) return .{ .dest = write.dest, .offset = write.offset, .layout_idx = write.layout_idx };
        const abi = self.layouts().builtinBoxAbi(write.layout_idx);
        const elem_layout = abi.elem_layout_idx orelse layout.Idx.zst;
        const allocation = try self.addAllocation(elem_layout, abi.elem_size, abi.elem_alignment, abi.contains_refcounted, null);
        const pointer = try self.rememberImagePart(key, try self.pointerValue(write.layout_idx, allocation.id, 0));
        try self.copyInto(write.dest, write.offset, pointer, size);
        return .{ .dest = allocation.payload, .offset = 0, .layout_idx = elem_layout };
    }

    /// Push the components of an image's struct at block offset `source`,
    /// each to be written at the reader's struct `base`, first on top.
    fn pushImageFields(
        self: *StaticInitializerMachine,
        pending: *std.ArrayList(ImageWrite),
        base: StoredBase,
        source: u32,
        source_layout: layout.Idx,
        item_types: []const check.ConstStore.ConstTypeId,
        item_plans: []const lir.Program.ConstPlanId,
    ) Allocator.Error!void {
        const base_layout = self.layoutValue(base.layout_idx);
        switch (base_layout.tag) {
            .struct_ => {},
            .zst, .box_of_zst => return,
            .hole, .dynamic, .scalar, .box, .list, .list_of_zst, .closure, .erased_callable, .ptr, .tag_union => staticDataInvariant("stored product had a non-struct layout"),
        }
        const source_store = &self.image_layouts.?.store;
        const source_value = source_store.getLayout(source_layout);
        if (source_value.tag != .struct_) staticDataInvariant("an image's product had a non-struct layout");
        const source_struct = source_value.getStruct().idx;
        const struct_idx = base_layout.getStruct().idx;
        try pending.ensureUnusedCapacity(self.allocator(), item_types.len);
        var index = item_types.len;
        while (index > 0) {
            index -= 1;
            const field_layout = self.layouts().getStructFieldLayoutByOriginalIndex(struct_idx, @intCast(index));
            if (self.layouts().layoutSize(self.layoutValue(field_layout)) == 0) continue;
            pending.appendAssumeCapacity(.{
                .dest = base.dest,
                .offset = base.offset + self.layouts().getStructFieldOffsetByOriginalIndex(struct_idx, @intCast(index)),
                .source = source + source_store.getStructFieldOffsetByOriginalIndex(source_struct, @intCast(index)),
                .ty = item_types[index],
                .source_layout = source_store.getStructFieldLayoutByOriginalIndex(source_struct, @intCast(index)),
                .plan = item_plans[index],
                .layout_idx = field_layout,
            });
        }
    }

    const StoredRequest = struct {
        node: Checked.ConstNodeId,
        plan: lir.Program.ConstPlanId,
        layout_idx: layout.Idx,
    };

    /// A stored node still to write: where its bytes go, at its layout.
    const StoredWrite = struct {
        dest: *SymbolicValue,
        offset: u32,
        request: StoredRequest,
    };

    /// How `assembleStored` builds a value from its parts' values.
    const StoredShape = union(enum) {
        list: struct { elem_layout: layout.Idx, capacity: u64 },
        product,
        tag: struct { variant: u32, payload_layout: layout.Idx },
    };

    /// Where a stored product's or tag's own bytes go: the destination it
    /// was asked to write, or the allocation a recursive type's box keeps it
    /// in, which the destination then points at.
    const StoredBase = struct {
        dest: *SymbolicValue,
        offset: u32,
        layout_idx: layout.Idx,
    };

    /// Write one stored node into its destination, and push its parts to be
    /// written into theirs. A node that owns an allocation (`sharesStored`)
    /// is frozen once: its descriptor is remembered when its allocation is
    /// made, and every later reader copies that descriptor.
    fn writeStored(self: *StaticInitializerMachine, pending: *std.ArrayList(StoredWrite), module: Checked.ModuleId, store_: *const Checked.ConstStore, write: StoredWrite) MaterializationError!void {
        // A part holding no function is stored as an image of its own,
        // frozen as a root's image is (`freezeStored`).
        if (store_.imageOf(write.request.node)) |image| {
            const value_layout = self.layoutValue(write.request.layout_idx);
            if (value_layout.tag == .zst) return;
            const value = if (try self.canFreezeBlock(store_.image(image), write.request.layout_idx))
                try self.freezeImage(store_, image, write.request.layout_idx)
            else
                try self.reencodeImage(module, store_, image, write.request.plan, write.request.layout_idx);
            return try self.copyInto(write.dest, write.offset, value, self.layouts().layoutSize(value_layout));
        }
        const request = self.unwrapStoredNominal(store_, write.request);
        const value_layout = self.layoutValue(request.layout_idx);
        if (value_layout.tag == .zst) return;
        const size = self.layouts().layoutSize(value_layout);
        if (write.offset > write.dest.bytes.len or size > write.dest.bytes.len - write.offset) staticDataInvariant("a stored value was written past its destination");
        const key = StoredValueKey.of(store_, request);
        const node = store_.get(request.node);
        const shared = self.sharesStored(node, request.layout_idx);
        if (shared) if (self.stored_values.get(key)) |existing| return try self.copyInto(write.dest, write.offset, existing, size);
        const a = self.allocator();
        const plans = self.lowered.lir_result.const_plans.items;
        switch (node) {
            .pending => staticDataInvariant("stored static data reached a pending ConstStore node"),
            .image, .fn_value, .boxy_fn, .crash, .checked_error => staticDataInvariant("stored static data reached a node that is not data"),
            .nominal => unreachable, // unwrapStoredNominal stepped past every nominal layer
            .list => |list| {
                const elem_plan = switch (plans[@backingInt(request.plan)]) {
                    .list => |elem| elem,
                    .pending, .layout_only, .zst, .scalar, .str, .box, .tuple, .record, .tag_union, .named, .fn_value, .erased_fn, .boxy_fn => staticDataInvariant("stored list had a non-list const plan"),
                };
                const value = value: {
                    const items = list.items;
                    const descriptor = try self.storedListValue(request.layout_idx, items.len, list.capacity, null);
                    const abi = self.layouts().builtinListAbi(request.layout_idx);
                    if (items.len == 0 or abi.elem_size == 0) break :value descriptor;
                    const elem_layout = abi.elem_layout_idx orelse staticDataInvariant("non-ZST stored list had no element layout");
                    const allocation = try self.addAllocation(
                        elem_layout,
                        @as(usize, abi.elem_size) * items.len,
                        abi.elem_alignment,
                        abi.contains_refcounted,
                        if (abi.contains_refcounted) items.len else null,
                    );
                    try descriptor.relocations.append(a, .{ .offset = 0, .target = .{ .allocation = allocation.id } });
                    try pending.ensureUnusedCapacity(a, items.len);
                    var index = items.len;
                    while (index > 0) {
                        index -= 1;
                        pending.appendAssumeCapacity(.{
                            .dest = allocation.payload,
                            .offset = @intCast(index * abi.elem_size),
                            .request = .{ .node = items[index], .plan = elem_plan, .layout_idx = elem_layout },
                        });
                    }
                    break :value descriptor;
                };
                try self.copyInto(write.dest, write.offset, try self.rememberStored(key, value), size);
            },
            .box => |payload| {
                const payload_plan = switch (plans[@backingInt(request.plan)]) {
                    .box => |boxed| boxed,
                    .pending, .layout_only, .zst, .scalar, .str, .list, .tuple, .record, .tag_union, .named, .fn_value, .erased_fn, .boxy_fn => staticDataInvariant("stored box had a non-box const plan"),
                };
                if (value_layout.tag == .box_of_zst) {
                    _ = try self.rememberStored(key, try self.newValue(request.layout_idx));
                    return;
                }
                const abi = self.layouts().builtinBoxAbi(request.layout_idx);
                const payload_layout = abi.elem_layout_idx orelse layout.Idx.zst;
                const allocation = try self.addAllocation(payload_layout, abi.elem_size, abi.elem_alignment, abi.contains_refcounted, null);
                const value = try self.rememberStored(key, try self.pointerValue(request.layout_idx, allocation.id, 0));
                try self.copyInto(write.dest, write.offset, value, size);
                try pending.append(a, .{ .dest = allocation.payload, .offset = 0, .request = .{ .node = payload, .plan = payload_plan, .layout_idx = payload_layout } });
            },
            .tuple, .record => |items| {
                const item_plans = switch (plans[@backingInt(request.plan)]) {
                    .tuple, .record => |item_plans| item_plans,
                    .pending, .layout_only, .zst, .scalar, .str, .list, .box, .tag_union, .named, .fn_value, .erased_fn, .boxy_fn => staticDataInvariant("stored product had a non-product const plan"),
                };
                if (item_plans.len != items.len) staticDataInvariant("stored product arity differed from its const plan");
                const base = try self.storedBase(write, key, request.layout_idx, size);
                const base_layout = self.layoutValue(base.layout_idx);
                switch (base_layout.tag) {
                    .struct_ => try self.pushStoredFields(pending, base, base_layout, items, item_plans),
                    .zst, .box_of_zst => {},
                    .box, .scalar, .list, .list_of_zst, .closure, .erased_callable, .ptr, .tag_union => staticDataInvariant("stored product had a non-struct layout"),
                    .hole => staticDataInvariant("a demand hole reached static data"),
                    .dynamic => staticDataInvariant("a dynamic value reached static data"),
                }
            },
            .tag => |tag| {
                const variants = switch (plans[@backingInt(request.plan)]) {
                    .tag_union => |variants| variants,
                    .pending, .layout_only, .zst, .scalar, .str, .list, .box, .tuple, .record, .named, .fn_value, .erased_fn, .boxy_fn => staticDataInvariant("stored tag had a non-tag-union const plan"),
                };
                const variant = for (variants) |candidate| {
                    if (std.mem.eql(u8, candidate.name, tag.tag_name)) break candidate;
                } else staticDataInvariant("stored tag named a variant its const plan lacks");
                if (variant.payloads.len != tag.payloads.len) staticDataInvariant("stored tag payload count differed from its const plan");
                const payload_layout = self.tagPayloadLayout(request.layout_idx, variant.discriminant);
                const base = try self.storedBase(write, key, request.layout_idx, size);
                const base_layout = self.layoutValue(base.layout_idx);
                if (base_layout.tag == .tag_union) {
                    const tag_data = self.layouts().getTagUnionData(base_layout.getTagUnion().idx);
                    tag_data.writeDiscriminant(base.dest.bytes.ptr + base.offset, variant.discriminant, self.target_usize);
                } else if (variant.discriminant != 0 and self.layouts().layoutSize(base_layout) == 0) {
                    staticDataInvariant("nonzero stored tag discriminant had a ZST layout");
                }
                const payload_base = self.layoutValue(payload_layout);
                if (tag.payloads.len == 0 or self.layouts().layoutSize(payload_base) == 0) return;
                if (tag.payloads.len == 1) {
                    return try pending.append(a, .{ .dest = base.dest, .offset = base.offset, .request = .{ .node = tag.payloads[0], .plan = variant.payloads[0], .layout_idx = payload_layout } });
                }
                if (payload_base.tag != .struct_) staticDataInvariant("multi-payload stored tag did not use a struct payload layout");
                try self.pushStoredFields(pending, .{ .dest = base.dest, .offset = base.offset, .layout_idx = payload_layout }, payload_base, tag.payloads, variant.payloads);
            },
        }
    }

    /// Where the bytes of a stored product or tag at `layout_idx` go. Behind
    /// a recursive type's box they go in an allocation of their own, whose
    /// pointer is written to the destination and remembered for the node's
    /// other readers.
    fn storedBase(self: *StaticInitializerMachine, write: StoredWrite, key: StoredValueKey, layout_idx: layout.Idx, size: u32) MaterializationError!StoredBase {
        if (self.layoutValue(layout_idx).tag != .box) return .{ .dest = write.dest, .offset = write.offset, .layout_idx = layout_idx };
        const abi = self.layouts().builtinBoxAbi(layout_idx);
        const elem_layout = abi.elem_layout_idx orelse layout.Idx.zst;
        const allocation = try self.addAllocation(elem_layout, abi.elem_size, abi.elem_alignment, abi.contains_refcounted, null);
        const pointer = try self.rememberStored(key, try self.pointerValue(layout_idx, allocation.id, 0));
        try self.copyInto(write.dest, write.offset, pointer, size);
        return .{ .dest = allocation.payload, .offset = 0, .layout_idx = elem_layout };
    }

    /// Push the fields `items` of the struct `struct_layout` at `base`, each
    /// to be written at its own offset and layout, first field on top.
    fn pushStoredFields(
        self: *StaticInitializerMachine,
        pending: *std.ArrayList(StoredWrite),
        base: StoredBase,
        struct_layout: layout.Layout,
        items: []const Checked.ConstNodeId,
        item_plans: []const lir.Program.ConstPlanId,
    ) Allocator.Error!void {
        const struct_idx = struct_layout.getStruct().idx;
        try pending.ensureUnusedCapacity(self.allocator(), items.len);
        var index = items.len;
        while (index > 0) {
            index -= 1;
            const field_layout = self.layouts().getStructFieldLayoutByOriginalIndex(struct_idx, @intCast(index));
            if (self.layouts().layoutSize(self.layoutValue(field_layout)) == 0) continue;
            pending.appendAssumeCapacity(.{
                .dest = base.dest,
                .offset = base.offset + self.layouts().getStructFieldOffsetByOriginalIndex(struct_idx, @intCast(index)),
                .request = .{ .node = items[index], .plan = item_plans[index], .layout_idx = field_layout },
            });
        }
    }

    /// `request` past every nominal layer of its node and its plan: a nominal
    /// shares its backing's layout, and a read's type may name a nominal the
    /// stored value does not, or the reverse (design.md "Compile-Time
    /// Evaluation And Static Storage").
    fn unwrapStoredNominal(self: *const StaticInitializerMachine, store_: *const Checked.ConstStore, start: StoredRequest) StoredRequest {
        var request = start;
        while (true) {
            var changed = false;
            switch (store_.get(request.node)) {
                .nominal => |nominal| {
                    request.node = nominal.backing;
                    changed = true;
                },
                .image, .pending, .list, .box, .tuple, .record, .crash, .checked_error, .tag, .fn_value, .boxy_fn => {},
            }
            switch (self.lowered.lir_result.const_plans.items[@backingInt(request.plan)]) {
                .named => |named| {
                    request.plan = named.backing;
                    changed = true;
                },
                .pending, .layout_only, .zst, .scalar, .str, .list, .box, .tuple, .record, .tag_union, .fn_value, .erased_fn, .boxy_fn => {},
            }
            if (!changed) return request;
        }
    }

    /// Whether the frozen value of stored `node` at `layout_idx` owns an
    /// allocation, which its readers share: a list, a box, a string too long
    /// for its descriptor, and a product or tag a recursive type keeps
    /// behind a box. Sharing them keeps freezing a value proportional to its
    /// stored nodes however many of them hold the same node.
    fn sharesStored(self: *const StaticInitializerMachine, node: check.ConstStore.ConstValue, layout_idx: layout.Idx) bool {
        return switch (node) {
            .list, .box => true,
            .image, .pending, .tuple, .record, .crash, .checked_error, .tag, .nominal, .fn_value, .boxy_fn => self.layoutValue(layout_idx).tag == .box,
        };
    }

    fn assembleStored(self: *StaticInitializerMachine, value_layout: layout.Idx, shape: StoredShape, values: []const *SymbolicValue) MaterializationError!*SymbolicValue {
        return switch (shape) {
            .list => |list| try self.storedListValue(value_layout, values.len, list.capacity, .{ .elem_layout = list.elem_layout, .items = values }),
            .product => blk: {
                const target = try self.allocAggregate(value_layout);
                const base_layout = self.layoutValue(target.base_layout);
                if (base_layout.tag != .struct_) break :blk target.outer;
                for (values, 0..) |field, index| {
                    const field_layout = self.layouts().getStructFieldLayoutByOriginalIndex(base_layout.getStruct().idx, @intCast(index));
                    const field_size = self.layouts().layoutSize(self.layoutValue(field_layout));
                    if (field_size == 0) continue;
                    const offset = self.layouts().getStructFieldOffsetByOriginalIndex(base_layout.getStruct().idx, @intCast(index));
                    try self.copyInto(target.base, offset, try self.storeComponent(field, field_layout), field_size);
                }
                break :blk target.outer;
            },
            .tag => |tag| blk: {
                const target = try self.allocAggregate(value_layout);
                const base_layout = self.layoutValue(target.base_layout);
                if (base_layout.tag == .tag_union) {
                    const tag_data = self.layouts().getTagUnionData(base_layout.getTagUnion().idx);
                    tag_data.writeDiscriminant(target.base.bytes.ptr, tag.variant, self.target_usize);
                } else if (tag.variant != 0 and target.base.bytes.len == 0) {
                    staticDataInvariant("nonzero stored tag discriminant had a ZST layout");
                }
                const payload_size = self.layouts().layoutSize(self.layoutValue(tag.payload_layout));
                if (payload_size != 0 and values.len != 0) {
                    const payload = if (values.len == 1) try self.storeComponent(values[0], tag.payload_layout) else payload: {
                        const payload_base = self.layoutValue(tag.payload_layout);
                        if (payload_base.tag != .struct_) staticDataInvariant("multi-payload stored tag did not use a struct payload layout");
                        const record = try self.newValue(tag.payload_layout);
                        for (values, 0..) |field, index| {
                            const field_layout = self.layouts().getStructFieldLayoutByOriginalIndex(payload_base.getStruct().idx, @intCast(index));
                            const field_size = self.layouts().layoutSize(self.layoutValue(field_layout));
                            if (field_size == 0) continue;
                            const offset = self.layouts().getStructFieldOffsetByOriginalIndex(payload_base.getStruct().idx, @intCast(index));
                            try self.copyInto(record, offset, try self.storeComponent(field, field_layout), field_size);
                        }
                        break :payload record;
                    };
                    try self.copyInto(target.base, 0, payload, payload_size);
                }
                break :blk target.outer;
            },
        };
    }

    /// A committed field or element layout explicitly includes any recursive
    /// indirection. Encode that box in static storage as well as its payload.
    fn storeComponent(self: *StaticInitializerMachine, value: *SymbolicValue, destination: layout.Idx) Allocator.Error!*SymbolicValue {
        if (value.layout_idx == destination) return value;
        const target = self.layoutValue(destination);
        if (target.tag == .box_of_zst) return self.newValue(destination);
        if (target.tag == .box) {
            const abi = self.layouts().builtinBoxAbi(destination);
            const payload = abi.elem_layout_idx orelse .zst;
            const child = try self.cloneValueAs(value, payload);
            const allocation = try self.addAllocation(payload, abi.elem_size, abi.elem_alignment, abi.contains_refcounted, null);
            try self.copyInto(allocation.payload, 0, child, abi.elem_size);
            return self.pointerValue(destination, allocation.id, 0);
        }
        return self.cloneValueAs(value, destination);
    }

    fn rememberStored(self: *StaticInitializerMachine, key: StoredValueKey, value: *SymbolicValue) Allocator.Error!*SymbolicValue {
        try self.stored_values.put(self.allocator(), key, value);
        return value;
    }

    /// A string holding `bytes` with room for `capacity`: in its descriptor
    /// when the capacity fits there, else in an allocation of its own. The
    /// allocation holds the bytes alone: the descriptor records the capacity,
    /// which the first copy of the string allocates
    /// (`builtins.str.RocStr.copyCapacity`).
    fn storedStr(self: *StaticInitializerMachine, bytes: []const u8, capacity: u64, layout_idx: layout.Idx) Allocator.Error!*SymbolicValue {
        return self.storedStrWithFile(bytes, capacity, layout_idx, null);
    }

    fn storedStrWithFile(self: *StaticInitializerMachine, bytes: []const u8, capacity: u64, layout_idx: layout.Idx, file: ?@import("base").SourceDigest) Allocator.Error!*SymbolicValue {
        if (capacity < bytes.len) staticDataInvariant("stored string capacity was below its length");
        const result = try self.newValue(layout_idx);
        const roc_str_size = self.word_size * builtins.str.RocStr.word_count;
        if (capacity < roc_str_size) {
            @memcpy(result.bytes[0..bytes.len], bytes);
            result.bytes[roc_str_size - 1] = builtins.str.RocStr.smallStrFlagByte(bytes.len);
            return result;
        }
        const encoded = builtins.str.RocStr.encodeCapacityForWidth(capacity);
        if (encoded > self.targetWordMax() or builtins.str.RocStr.decodeCapacityForWidth(encoded) != capacity) return error.OutOfMemory;
        // A string with no bytes still points into an allocation, whose
        // static refcount is what keeps the runtime from writing through it.
        const backing = if (file) |digest| try self.fileBacking(digest.bytes, bytes) else blk: {
            const allocation = try self.addAllocation(.u8, bytes.len, self.word_size, false, null);
            @memcpy(allocation.payload.bytes, bytes);
            break :blk allocation.id;
        };
        try result.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .allocation = backing },
        });
        self.writeTargetWord(result.bytes, self.word_size, encoded);
        self.writeTargetWord(result.bytes, self.word_size * 2, bytes.len);
        return result;
    }

    /// The bytes of the string descriptor `value`.
    fn symbolicStrBytes(self: *const StaticInitializerMachine, value: *const SymbolicValue) []const u8 {
        const roc_str_size = self.word_size * builtins.str.RocStr.word_count;
        if (value.bytes.len != roc_str_size) staticDataInvariant("static string had a non-string size");
        const flag = value.bytes[roc_str_size - 1];
        if (flag & builtins.str.RocStr.small_str_flag != 0) return value.bytes[0..builtins.str.RocStr.smallStrLenFromFlagByte(flag)];
        const len: usize = @intCast(self.readTargetWord(value.bytes, self.word_size * 2));
        for (value.relocations.items) |relocation| {
            if (relocation.offset != 0) continue;
            const backing = switch (relocation.target) {
                .allocation => |id| self.allocations.items[@backingInt(id)].payload.bytes,
                .image_block => |block| self.image_blocks.items[block].bytes,
                .frozen_symbol, .procedure, .rc_helper => staticDataInvariant("a static string did not point into an allocation"),
            };
            const start: usize = @intCast(relocation.addend);
            return backing[start..][0..len];
        }
        staticDataInvariant("a static big string had no bytes pointer");
    }

    fn targetWordMax(self: *const StaticInitializerMachine) u64 {
        const unused_bits: std.math.Log2Int(u64) = @intCast((8 - self.word_size) * 8);
        return @as(u64, std.math.maxInt(u64)) >> unused_bits;
    }

    /// The largest capacity a list of zero-sized items records on the target.
    fn maxZeroSizedCapacity(self: *const StaticInitializerMachine) u64 {
        return builtins.list.RocList.decodeCapacityForWidth(self.targetWordMax());
    }

    const StoredItems = struct {
        elem_layout: layout.Idx,
        items: []const *SymbolicValue,
    };

    /// A list of `len` items with room for `capacity`, written into one
    /// allocation from `items`. The allocation holds the items alone: the
    /// descriptor records the capacity, which the first copy of the list
    /// allocates (`builtins.list.RocList.copyCapacity`). A null `items`
    /// leaves a non-empty list's allocation to the caller.
    fn storedListValue(self: *StaticInitializerMachine, layout_idx: layout.Idx, len: usize, capacity: u64, items: ?StoredItems) Allocator.Error!*SymbolicValue {
        const result = try self.newValue(layout_idx);
        const abi = self.layouts().builtinListAbi(layout_idx);
        self.writeTargetWord(result.bytes, self.word_size, len);
        // Zero-sized items occupy no allocation, so such a list's capacity
        // is a count alone, bounded by what the target's word encodes.
        if (abi.elem_size == 0) {
            try self.writeListCapacity(result, @max(len, @min(capacity, self.maxZeroSizedCapacity())));
            return result;
        }
        try self.writeListCapacity(result, capacity);
        if (len == 0) {
            if (capacity != 0) try self.pointAtEmptyListAllocation(result, abi);
            return result;
        }
        const written = items orelse return result;
        const allocation = try self.addAllocation(
            written.elem_layout,
            @as(usize, abi.elem_size) * len,
            abi.elem_alignment,
            abi.contains_refcounted,
            if (abi.contains_refcounted) len else null,
        );
        for (written.items, 0..) |item, index| try self.copyInto(allocation.payload, @intCast(index * abi.elem_size), try self.storeComponent(item, written.elem_layout), abi.elem_size);
        try result.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .allocation = allocation.id },
        });
        return result;
    }

    /// Record `capacity` in the list descriptor `value`. A capacity the
    /// target's word cannot encode is past what that target can address.
    fn writeListCapacity(self: *StaticInitializerMachine, value: *SymbolicValue, capacity: u64) Allocator.Error!void {
        const encoded = builtins.list.RocList.encodeCapacityForWidth(capacity);
        if (encoded > self.targetWordMax() or builtins.list.RocList.decodeCapacityForWidth(encoded) != capacity) return error.OutOfMemory;
        self.writeTargetWord(value.bytes, self.word_size * 2, encoded);
    }

    /// Give the non-empty list descriptor `value` an allocation of its own
    /// when it is a view into a shared one, whose capacity word names that
    /// allocation instead of a capacity. A list that records a capacity
    /// points at the start of its allocation.
    fn ownListItems(self: *StaticInitializerMachine, value: *SymbolicValue, abi: layout.Store.BuiltinListAbi, len: usize) Allocator.Error!void {
        var items: ?SymbolicRelocation = null;
        var is_view = false;
        for (value.relocations.items) |relocation| {
            if (relocation.offset == 0) items = relocation;
            if (relocation.offset == self.word_size * 2) is_view = true;
        }
        if (!is_view) return;
        const source = items orelse staticDataInvariant("a static list view had no items pointer");
        const source_allocation = switch (source.target) {
            .allocation => |id| self.allocations.items[@backingInt(id)],
            // An image's lists record their capacity and are never views.
            .image_block, .frozen_symbol, .procedure, .rc_helper => staticDataInvariant("a static list view did not point into an allocation"),
        };
        if (abi.contains_refcounted) staticDataInvariant("a static list view held refcounted items");
        const elem_layout = abi.elem_layout_idx orelse staticDataInvariant("non-ZST static list had no element layout");
        const byte_count = @as(usize, abi.elem_size) * len;
        const allocation = try self.addAllocation(elem_layout, byte_count, abi.elem_alignment, false, null);
        const start: usize = @intCast(source.addend);
        @memcpy(allocation.payload.bytes, source_allocation.payload.bytes[start..][0..byte_count]);
        value.relocations.clearRetainingCapacity();
        try value.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .allocation = allocation.id },
        });
    }

    /// Point the empty list descriptor `value` at an allocation holding no
    /// items. A list with capacity always points into an allocation, whose
    /// static refcount is what keeps the runtime from writing through it.
    fn pointAtEmptyListAllocation(self: *StaticInitializerMachine, value: *SymbolicValue, abi: layout.Store.BuiltinListAbi) Allocator.Error!void {
        const elem_layout = abi.elem_layout_idx orelse staticDataInvariant("non-ZST static list had no element layout");
        const allocation = try self.addAllocation(elem_layout, 0, abi.elem_alignment, abi.contains_refcounted, if (abi.contains_refcounted) 0 else null);
        try value.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .allocation = allocation.id },
        });
    }

    /// A packed list: its canonical item bytes laid out at the element layout.
    fn readFrozenValue(self: *StaticInitializerMachine, symbol: StaticDataSymbolId, value_layout: layout.Idx) MaterializationError!*SymbolicValue {
        const source = self.lowered.frozen_static_data.?.exports[@backingInt(symbol)];
        return self.readFrozenRange(symbol, value_layout, source.symbol_offset, self.layouts().layoutSize(self.layoutValue(value_layout)));
    }

    fn readFrozenRange(self: *StaticInitializerMachine, symbol: StaticDataSymbolId, value_layout: layout.Idx, start: usize, size: usize) MaterializationError!*SymbolicValue {
        const frozen = self.lowered.frozen_static_data.?;
        const source = frozen.exports[@backingInt(symbol)];
        const end = start + size;
        if (end > source.bytes.len) staticDataInvariant("frozen symbol does not contain its explicit value layout");
        const value = try self.allocator().create(SymbolicValue);
        value.* = .{
            .layout_idx = value_layout,
            .bytes = try self.allocator().dupe(u8, source.bytes[start..end]),
            .relocations = .empty,
        };
        for (source.relocations) |relocation| {
            if (relocation.offset < start or relocation.offset >= end) continue;
            const target: SymbolicRelocation.Target = switch (relocation.target) {
                .data_symbol => |id| .{ .frozen_symbol = id },
                .named => if (relocation.procedure.get()) |proc|
                    .{ .procedure = proc }
                else if (relocation.rc_helper) |helper|
                    .{ .rc_helper = helper }
                else
                    staticDataInvariant("frozen value has an untyped named relocation"),
            };
            try value.relocations.append(self.allocator(), .{
                .offset = @intCast(relocation.offset - start),
                .target = target,
                .addend = relocation.addend,
                .kind = relocation.kind,
                .callable_capture_offset = relocation.callable_capture_offset.get(),
            });
        }
        return value;
    }

    fn evaluateProc(
        self: *StaticInitializerMachine,
        proc_id: lir.LIR.LirProcSpecId,
    ) MaterializationError!*SymbolicValue {
        const proc = self.store().getProcSpec(proc_id);
        if (!proc.is_static_initializer) {
            staticDataInvariant("static materializer was asked to execute a runtime procedure");
        }
        if (!proc.args.isEmpty()) staticDataInvariant("static initializer procedure had runtime arguments");
        if (proc.hosted.get() != null) staticDataInvariant("static initializer procedure was hosted");
        const body = proc.body.get() orelse staticDataInvariant("static initializer procedure had no body");
        const frame = try self.pushFrame();
        defer self.popFrame();
        const locals = frame.slots;

        var current = body;
        while (true) {
            switch (self.store().getCFStmt(current)) {
                .assign_ref => |assign| {
                    const target_layout = self.store().getLocal(assign.target).layout_idx;
                    const value = try self.evalRef(locals, assign.op, target_layout);
                    try self.setLocal(frame, assign.target, value);
                    current = assign.next;
                },
                .assign_literal => |assign| {
                    const target_layout = self.store().getLocal(assign.target).layout_idx;
                    try self.setLocal(frame, assign.target, try self.evalLiteral(assign.value, target_layout));
                    current = assign.next;
                },
                .assign_packed_erased_fn => |assign| {
                    const target_layout = self.store().getLocal(assign.target).layout_idx;
                    try self.setLocal(frame, assign.target, try self.evalPackedErasedFn(locals, self.store().stmtRow(assign.data), target_layout));
                    current = assign.next;
                },
                .assign_low_level => |assign| {
                    const target_layout = self.store().getLocal(assign.target).layout_idx;
                    try self.setLocal(frame, assign.target, try self.evalLowLevel(locals, assign.op, assign.args, target_layout));
                    current = assign.next;
                },
                .assign_list => |assign| {
                    const target_layout = self.store().getLocal(assign.target).layout_idx;
                    try self.setLocal(frame, assign.target, try self.evalList(locals, assign.elems, target_layout));
                    current = assign.next;
                },
                .assign_struct => |assign| {
                    const target_layout = self.store().getLocal(assign.target).layout_idx;
                    try self.setLocal(frame, assign.target, try self.evalStruct(locals, assign.fields, target_layout));
                    current = assign.next;
                },
                .assign_tag => |assign| {
                    const target_layout = self.store().getLocal(assign.target).layout_idx;
                    try self.setLocal(frame, assign.target, try self.evalTag(
                        locals,
                        assign.variant_index,
                        assign.discriminant,
                        assign.payload,
                        target_layout,
                    ));
                    current = assign.next;
                },
                .set_local => |assign| {
                    const source = local(locals, assign.value);
                    const target_layout = self.store().getLocal(assign.target).layout_idx;
                    try self.setLocal(frame, assign.target, try self.cloneValueAs(source, target_layout));
                    current = assign.next;
                },
                inline .incref, .decref, .decref_if_initialized, .free => |arc| current = arc.next,
                .ret => |ret| {
                    const value = local(locals, ret.value);
                    if (value.layout_idx != proc.ret_layout) {
                        return try self.cloneValueAs(value, proc.ret_layout);
                    }
                    return value;
                },
                .init_uninitialized,
                .assign_call,
                .assign_call_erased,
                .store_struct,
                .store_tag,
                .dyn,
                .debug,
                .expect,
                .expect_err,
                .runtime_error,
                .comptime_exhaustiveness_failed,
                .switch_stmt,
                .switch_initialized_payload,
                .str_match,
                .str_match_set,
                .join,
                .jump,
                .crash,
                => invariant("static data invariant violated: {s} in initializer {d} is not construction LIR", .{
                    @tagName(self.store().getCFStmt(current)),
                    @backingInt(proc_id),
                }),
            }
        }
    }

    fn evalRef(
        self: *StaticInitializerMachine,
        locals: []const ?*SymbolicValue,
        op: lir.LIR.RefOp,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        return switch (op.kind) {
            .local => try self.cloneValueAs(local(locals, op.source), target_layout),
            inline .list_reinterpret, .nominal => try self.cloneValueAs(local(locals, op.source), target_layout),
            .discriminant,
            .field,
            .tag_payload,
            .tag_payload_struct,
            => staticDataInvariant("projection reached construction-only static initializer"),
        };
    }

    fn evalLiteral(
        self: *StaticInitializerMachine,
        literal: lir.LIR.LiteralValue,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        const value = try self.newValue(target_layout);
        switch (literal) {
            .i64_literal => |int| self.writeSigned(value.bytes, int.value),
            .i128_literal => |int_id| blk_int: {
                const int = self.store().stmtRow(int_id);
                break :blk_int self.writeSigned(value.bytes, int.value);
            },
            .f64_literal => |float| std.mem.writeInt(u64, value.bytes[0..8], @bitCast(float), .little),
            .f32_literal => |float| std.mem.writeInt(u32, value.bytes[0..4], @bitCast(float), .little),
            .dec_literal => |dec| std.mem.writeInt(i128, value.bytes[0..16], dec, .little),
            .str_literal => |str| return try self.evalStr(str, target_layout),
            .static_data => |read| return try self.cloneValueAs(try self.evaluateStatic(read.id), target_layout),
            .bytes_literal => |list| return try self.evalBytes(list, target_layout),
            .proc_ref => |proc| try value.relocations.append(self.allocator(), .{
                .offset = 0,
                .target = .{ .procedure = proc },
                .kind = .function_pointer,
            }),
        }
        return value;
    }

    fn writeSigned(_: *StaticInitializerMachine, bytes: []u8, value: anytype) void {
        const Bits = @Int(.unsigned, @bitSizeOf(@TypeOf(value)));
        const bits: Bits = @bitCast(value);
        switch (bytes.len) {
            0 => {},
            1 => std.mem.writeInt(u8, bytes[0..1], @truncate(bits), .little),
            2 => std.mem.writeInt(u16, bytes[0..2], @truncate(bits), .little),
            4 => std.mem.writeInt(u32, bytes[0..4], @truncate(bits), .little),
            8 => std.mem.writeInt(u64, bytes[0..8], @truncate(bits), .little),
            16 => if (Bits == u128)
                std.mem.writeInt(u128, bytes[0..16], bits, .little)
            else
                staticDataInvariant(@typeName(@TypeOf(value)) ++ " static initializer literal had unsupported layout size"),
            else => staticDataInvariant(@typeName(@TypeOf(value)) ++ " static initializer literal had unsupported layout size"),
        }
    }

    fn readTargetWord(self: *const StaticInitializerMachine, bytes: []const u8, offset: u32) u64 {
        return switch (self.word_size) {
            4 => std.mem.readInt(u32, bytes[offset..][0..4], .little),
            8 => std.mem.readInt(u64, bytes[offset..][0..8], .little),
            else => unreachable, // word_size comes from TargetUsize.size(), which is 4 or 8
        };
    }

    /// The value of a `U64` scalar local.
    fn readU64(_: *const StaticInitializerMachine, value: *const SymbolicValue) u64 {
        if (value.bytes.len != 8 or value.relocations.items.len != 0) staticDataInvariant("static initializer capacity operand was not a U64 scalar");
        return std.mem.readInt(u64, value.bytes[0..8], .little);
    }

    fn writeTargetWord(self: *const StaticInitializerMachine, bytes: []u8, offset: u32, word: u64) void {
        const unused_bits: std.math.Log2Int(u64) = @intCast((8 - self.word_size) * 8);
        const max_word = @as(u64, std.math.maxInt(u64)) >> unused_bits;
        if (word > max_word) staticDataInvariant("static initializer word exceeded target usize");
        switch (self.word_size) {
            4 => std.mem.writeInt(u32, bytes[offset..][0..4], @intCast(word), .little),
            8 => std.mem.writeInt(u64, bytes[offset..][0..8], word, .little),
            else => unreachable, // word_size comes from TargetUsize.size(), which is 4 or 8
        }
    }

    fn copyInto(
        self: *StaticInitializerMachine,
        dest: *SymbolicValue,
        dest_offset: u32,
        source: *const SymbolicValue,
        size: u32,
    ) Allocator.Error!void {
        if (size == 0) return;
        if (size > source.bytes.len or dest_offset > dest.bytes.len or size > dest.bytes.len - dest_offset) {
            staticDataInvariant("static initializer aggregate copy exceeded target bytes");
        }
        @memcpy(dest.bytes[dest_offset..][0..size], source.bytes[0..size]);
        for (source.relocations.items) |relocation| {
            if (relocation.offset >= size) {
                staticDataInvariant("static initializer copied a partial value containing an out-of-range relocation");
            }
            var shifted = relocation;
            shifted.offset += dest_offset;
            try dest.relocations.append(self.allocator(), shifted);
        }
    }

    const NewAllocation = struct { id: SymbolicAllocationId, payload: *SymbolicValue };

    fn addAllocation(
        self: *StaticInitializerMachine,
        payload_layout: layout.Idx,
        payload_size: usize,
        alignment: u32,
        contains_refcounted: bool,
        list_element_count: ?usize,
    ) Allocator.Error!NewAllocation {
        const allocation = try self.allocator().create(SymbolicAllocation);
        try self.allocations.ensureUnusedCapacity(self.allocator(), 1);
        const data_offset = staticDataPtrOffset(self.word_size, alignment, contains_refcounted);
        const node = try self.arena.child_allocator.alloc(u8, data_offset + payload_size);
        @memset(node, 0);
        allocation.* = .{
            .payload = .{
                .layout_idx = payload_layout,
                .bytes = node[data_offset..],
                .relocations = .empty,
            },
            .alignment = alignment,
            .contains_refcounted = contains_refcounted,
            .list_element_count = list_element_count,
            .node = node,
            .data_offset = data_offset,
        };
        const id: SymbolicAllocationId = @fromBackingInt(@intCast(@as(u32, @intCast(self.allocations.items.len))));
        self.allocations.appendAssumeCapacity(allocation);
        return .{ .id = id, .payload = &allocation.payload };
    }

    fn pointerValue(
        self: *StaticInitializerMachine,
        layout_idx: layout.Idx,
        allocation: SymbolicAllocationId,
        addend: i64,
    ) Allocator.Error!*SymbolicValue {
        const result = try self.newValue(layout_idx);
        if (result.bytes.len != self.word_size) {
            staticDataInvariant("static initializer allocation pointer had non-pointer-sized layout");
        }
        try result.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .allocation = allocation },
            .addend = addend,
        });
        return result;
    }

    fn stringBacking(
        self: *StaticInitializerMachine,
        backing_id: @import("base").StringLiteral.Idx,
    ) Allocator.Error!SymbolicAllocationId {
        if (self.output_backings == null) self.output_backings = try @import("base").StringLiteral.OutputBackings.init(self.allocator(), &self.store().strings, &self.store().string_builder);
        const literal = self.output_backings.?.resolve(&self.store().strings, backing_id);
        if (self.string_backings.get(literal.id)) |id| return id;
        const backing = self.store().getString(backing_id);
        // A shared blob holds a packed scalar list as well as text, so its
        // elements may need more than a word's alignment (Dec, I128, U128).
        // The allocation's header is padded to it (`staticDataPtrOffset`), as
        // the dev backend's StaticStringData.build pads its own.
        const alignment = @max(self.word_size, literal.alignment);
        const allocation = try self.addAllocation(.u8, backing.len, alignment, false, null);
        @memcpy(allocation.payload.bytes, backing);
        try self.string_backings.put(self.allocator(), literal.id, allocation.id);
        return allocation.id;
    }

    fn validateLiteralView(self: *const StaticInitializerMachine, literal: lir.LIR.StrLiteral) []const u8 {
        const backing = self.store().getStringLiteralBacking(literal);
        const offset: usize = literal.offset;
        const len: usize = literal.len;
        if (offset > backing.len or len > backing.len - offset) {
            staticDataInvariant("static initializer string literal view exceeded its backing");
        }
        return backing[offset..][0..len];
    }

    fn evalStr(
        self: *StaticInitializerMachine,
        literal: lir.LIR.StrLiteral,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        const result = try self.newValue(target_layout);
        const backing = self.store().getStringLiteralBacking(literal);
        const bytes = self.validateLiteralView(literal);
        const roc_str_size = self.word_size * builtins.str.RocStr.word_count;
        if (backing.len < roc_str_size and bytes.len < roc_str_size) {
            @memcpy(result.bytes[0..bytes.len], bytes);
            result.bytes[roc_str_size - 1] = builtins.str.RocStr.smallStrFlagByte(bytes.len);
            return result;
        }

        const allocation = try self.stringBacking(literal.backing);
        try result.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .allocation = allocation },
            .addend = literal.offset,
        });
        const whole_backing = literal.offset == 0 and @as(usize, literal.len) == backing.len;
        if (whole_backing) {
            self.writeTargetWord(
                result.bytes,
                self.word_size,
                builtins.str.RocStr.encodeCapacityForWidth(bytes.len),
            );
        } else {
            try result.relocations.append(self.allocator(), .{
                .offset = self.word_size,
                .target = .{ .allocation = allocation },
                .addend = 1,
            });
        }
        self.writeTargetWord(result.bytes, self.word_size * 2, bytes.len);
        return result;
    }

    fn evalBytes(
        self: *StaticInitializerMachine,
        literal: lir.LIR.ListLiteral,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        const result = try self.newValue(target_layout);
        const backing = self.store().getStringLiteralBacking(literal.bytes);
        const bytes = self.validateLiteralView(literal.bytes);
        if (bytes.len == 0) {
            self.writeTargetWord(result.bytes, self.word_size, literal.len);
            self.writeTargetWord(result.bytes, self.word_size * 2, builtins.list.RocList.encodeCapacityForWidth(literal.len));
            return result;
        }

        const allocation = try self.stringBacking(literal.bytes.backing);
        try result.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .allocation = allocation },
            .addend = literal.bytes.offset,
        });
        self.writeTargetWord(result.bytes, self.word_size, literal.len);
        const whole_backing = literal.bytes.offset == 0 and @as(usize, literal.bytes.len) == backing.len;
        if (whole_backing) {
            self.writeTargetWord(
                result.bytes,
                self.word_size * 2,
                builtins.list.RocList.encodeCapacityForWidth(literal.len),
            );
        } else {
            try result.relocations.append(self.allocator(), .{
                .offset = self.word_size * 2,
                .target = .{ .allocation = allocation },
                .addend = 1,
            });
        }
        return result;
    }

    fn evalList(
        self: *StaticInitializerMachine,
        locals: []const ?*SymbolicValue,
        elems_span: lir.LIR.LocalSpan,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        const result = try self.newValue(target_layout);
        const elems = self.store().getLocalSpan(elems_span);
        self.writeTargetWord(result.bytes, self.word_size, elems.len);
        self.writeTargetWord(
            result.bytes,
            self.word_size * 2,
            builtins.list.RocList.encodeCapacityForWidth(elems.len),
        );
        if (elems.len == 0) return result;

        const abi = self.layouts().builtinListAbi(target_layout);
        if (abi.elem_size == 0) return result;
        const elem_layout = abi.elem_layout_idx orelse
            staticDataInvariant("non-ZST static initializer list had no element layout");
        const allocation = try self.addAllocation(
            elem_layout,
            @as(usize, abi.elem_size) * elems.len,
            abi.elem_alignment,
            abi.contains_refcounted,
            if (abi.contains_refcounted) elems.len else null,
        );
        for (0..elems.len) |index| {
            const elem_local = GuardedList.at(elems, index);
            const elem = try self.cloneValueAs(local(locals, elem_local), elem_layout);
            try self.copyInto(allocation.payload, @intCast(index * abi.elem_size), elem, abi.elem_size);
        }
        try result.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .allocation = allocation.id },
        });
        return result;
    }

    const AggregateTarget = struct {
        outer: *SymbolicValue,
        base: *SymbolicValue,
        base_layout: layout.Idx,
    };

    fn allocAggregate(
        self: *StaticInitializerMachine,
        target_layout: layout.Idx,
    ) MaterializationError!AggregateTarget {
        const target = self.layoutValue(target_layout);
        return switch (target.tag) {
            .hole => staticDataInvariant("a demand hole reached static data"),
            .dynamic => staticDataInvariant("a dynamic value reached static data"),
            .zst => blk: {
                const value = try self.newValue(target_layout);
                break :blk .{ .outer = value, .base = value, .base_layout = target_layout };
            },
            .box_of_zst => blk: {
                const outer = try self.newValue(target_layout);
                const base = try self.newValue(.zst);
                break :blk .{ .outer = outer, .base = base, .base_layout = .zst };
            },
            .box => blk: {
                const abi = self.layouts().builtinBoxAbi(target_layout);
                const elem_layout = abi.elem_layout_idx orelse .zst;
                const allocation = try self.addAllocation(
                    elem_layout,
                    abi.elem_size,
                    abi.elem_alignment,
                    abi.contains_refcounted,
                    null,
                );
                const outer = try self.pointerValue(target_layout, allocation.id, 0);
                break :blk .{ .outer = outer, .base = allocation.payload, .base_layout = elem_layout };
            },
            .struct_, .tag_union => blk: {
                const value = try self.newValue(target_layout);
                break :blk .{ .outer = value, .base = value, .base_layout = target_layout };
            },
            .scalar,
            .list,
            .list_of_zst,
            .closure,
            .erased_callable,
            .ptr,
            => staticDataInvariant("static initializer aggregate target had non-aggregate layout"),
        };
    }

    fn evalStruct(
        self: *StaticInitializerMachine,
        locals: []const ?*SymbolicValue,
        fields_span: lir.LIR.LocalSpan,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        const fields = self.store().getLocalSpan(fields_span);
        const target = try self.allocAggregate(target_layout);
        const base_layout = self.layoutValue(target.base_layout);
        if (base_layout.tag != .struct_) {
            if (fields.len != 0) staticDataInvariant("static initializer ZST struct had runtime fields");
            return target.outer;
        }
        for (0..fields.len) |index| {
            const field_layout = self.layouts().getStructFieldLayoutByOriginalIndex(
                base_layout.getStruct().idx,
                @intCast(index),
            );
            const field_size = self.layouts().layoutSize(self.layoutValue(field_layout));
            if (field_size == 0) continue;
            const field_offset = self.layouts().getStructFieldOffsetByOriginalIndex(
                base_layout.getStruct().idx,
                @intCast(index),
            );
            const field_local = GuardedList.at(fields, index);
            const field = try self.cloneValueAs(local(locals, field_local), field_layout);
            try self.copyInto(target.base, field_offset, field, field_size);
        }
        return target.outer;
    }

    fn tagPayloadLayout(
        self: *const StaticInitializerMachine,
        union_layout: layout.Idx,
        variant_index: u32,
    ) layout.Idx {
        const outer = self.layoutValue(union_layout);
        const tag_layout = switch (outer.tag) {
            .tag_union => outer,
            .hole => staticDataInvariant("a demand hole reached static data"),
            .dynamic => staticDataInvariant("a dynamic value reached static data"),
            .box => self.layoutValue(self.layouts().builtinBoxAbi(union_layout).elem_layout_idx orelse .zst),
            .scalar,
            .box_of_zst,
            .list,
            .list_of_zst,
            .struct_,
            .closure,
            .erased_callable,
            .zst,
            .ptr,
            => return .zst,
        };
        if (tag_layout.tag != .tag_union) return .zst;
        const info = self.layouts().getTagUnionInfo(tag_layout);
        if (variant_index >= info.variants.len) return .zst;
        return info.variants.get(variant_index).payload_layout;
    }

    fn evalTag(
        self: *StaticInitializerMachine,
        locals: []const ?*SymbolicValue,
        variant_index: u32,
        discriminant: u32,
        payload_local: ?lir.LIR.LocalId,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        const target = try self.allocAggregate(target_layout);
        const base_layout = self.layoutValue(target.base_layout);
        if (base_layout.tag == .tag_union) {
            const tag_data = self.layouts().getTagUnionData(base_layout.getTagUnion().idx);
            tag_data.writeDiscriminant(target.base.bytes.ptr, discriminant, self.target_usize);
        } else if (discriminant != 0 and target.base.bytes.len == 0) {
            staticDataInvariant("nonzero static initializer tag discriminant had a ZST layout");
        }

        if (payload_local) |payload_id| {
            const payload_layout = self.tagPayloadLayout(target_layout, variant_index);
            const payload_size = self.layouts().layoutSize(self.layoutValue(payload_layout));
            if (payload_size != 0) {
                const payload = try self.cloneValueAs(local(locals, payload_id), payload_layout);
                try self.copyInto(target.base, 0, payload, payload_size);
            }
        }
        return target.outer;
    }

    fn evalLowLevel(
        self: *StaticInitializerMachine,
        locals: []const ?*SymbolicValue,
        op: lir.LIR.LowLevel,
        args_span: lir.LIR.LocalSpan,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        const args = self.store().getLocalSpan(args_span);
        const target = self.layoutValue(target_layout);
        // A restored list with spare capacity is the reservation it was
        // evaluated with (`constListWithSpareCapacity`), which here becomes
        // the capacity its descriptor records.
        if (op == .list_with_capacity) {
            if (args.len != 1) staticDataInvariant("static initializer list_with_capacity arity differed from one");
            if (target.tag != .list and target.tag != .list_of_zst) staticDataInvariant("static initializer list_with_capacity had non-list target layout");
            return self.storedListValue(target_layout, 0, self.readU64(local(locals, GuardedList.at(args, 0))), null);
        }
        if (op == .list_reserve) {
            if (args.len != 2) staticDataInvariant("static initializer list_reserve arity differed from two");
            if (target.tag != .list and target.tag != .list_of_zst) staticDataInvariant("static initializer list_reserve had non-list target layout");
            const result = try self.cloneValueAs(local(locals, GuardedList.at(args, 0)), target_layout);
            const abi = self.layouts().builtinListAbi(target_layout);
            const len = self.readTargetWord(result.bytes, self.word_size);
            if (len == 0) staticDataInvariant("static initializer list_reserve was given an empty list");
            const spare = self.readU64(local(locals, GuardedList.at(args, 1)));
            // Zero-sized items occupy no allocation, so the reservation is a
            // count alone, bounded by what the target's word encodes.
            if (abi.elem_size == 0) {
                try self.writeListCapacity(result, @max(len, @min(len +| spare, self.maxZeroSizedCapacity())));
                return result;
            }
            try self.ownListItems(result, abi, @intCast(len));
            try self.writeListCapacity(result, std.math.add(u64, len, spare) catch return error.OutOfMemory);
            return result;
        }
        // A restored string with spare capacity, likewise
        // (`constStrWithSpareCapacity`).
        if (op == .str_reserve) {
            if (args.len != 2) staticDataInvariant("static initializer str_reserve arity differed from two");
            const bytes = self.symbolicStrBytes(local(locals, GuardedList.at(args, 0)));
            const spare = self.readU64(local(locals, GuardedList.at(args, 1)));
            return self.storedStr(bytes, std.math.add(u64, bytes.len, spare) catch return error.OutOfMemory, target_layout);
        }
        // A recursive value's slot is allocated before the value that captures
        // it is built, stored into once the value is, and read from there.
        if (op == .box_alloc_zeroed) {
            if (args.len != 0) staticDataInvariant("static initializer box_alloc_zeroed had arguments");
            return (try self.reserveBox(target_layout)).value;
        }
        if (op == .ptr_store) {
            if (args.len != 2) staticDataInvariant("static initializer ptr_store arity differed from two");
            if (self.boxPayload(local(locals, GuardedList.at(args, 0)))) |payload| {
                const value = try self.cloneValueAs(local(locals, GuardedList.at(args, 1)), payload.layout_idx);
                try self.copyInto(payload, 0, value, @intCast(payload.bytes.len));
            }
            return self.newValue(target_layout);
        }
        if (op == .box_unbox or op == .box_unbox_borrowed) {
            if (args.len != 1) staticDataInvariant("static initializer box_unbox arity differed from one");
            const payload = self.boxPayload(local(locals, GuardedList.at(args, 0))) orelse return self.newValue(target_layout);
            return self.cloneValueAs(payload, target_layout);
        }
        if (op != .box_box) {
            staticDataInvariant("non-construction low-level operation reached static initializer materialization");
        }
        if (args.len != 1) staticDataInvariant("static initializer box_box arity differed from one");
        const reserved = try self.reserveBox(target_layout);
        if (reserved.payload) |payload| {
            const arg = try self.cloneValueAs(local(locals, GuardedList.at(args, 0)), payload.layout_idx);
            try self.copyInto(payload, 0, arg, @intCast(payload.bytes.len));
        }
        return reserved.value;
    }

    const ReservedBox = struct {
        value: *SymbolicValue,
        /// The allocation's payload, zeroed; null when it holds no bytes.
        payload: ?*SymbolicValue,
    };

    /// A box of `box_layout` whose payload is yet to be written.
    fn reserveBox(self: *StaticInitializerMachine, box_layout: layout.Idx) MaterializationError!ReservedBox {
        const tag = self.layoutValue(box_layout).tag;
        if (tag == .box_of_zst) return .{ .value = try self.newValue(box_layout), .payload = null };
        if (tag != .box) staticDataInvariant("static initializer box had non-box layout");
        const abi = self.layouts().builtinBoxAbi(box_layout);
        const allocation = try self.addAllocation(abi.elem_layout_idx orelse .zst, abi.elem_size, abi.elem_alignment, abi.contains_refcounted, null);
        return .{ .value = try self.pointerValue(box_layout, allocation.id, 0), .payload = allocation.payload };
    }

    /// The payload `box`, built by this materialization, points to; null for
    /// a box of a zero-sized value, which has no allocation.
    fn boxPayload(self: *const StaticInitializerMachine, box: *const SymbolicValue) ?*SymbolicValue {
        const tag = self.layoutValue(box.layout_idx).tag;
        if (tag == .box_of_zst) return null;
        if (tag != .box) staticDataInvariant("static initializer read the payload of a non-box value");
        if (box.relocations.items.len != 1) staticDataInvariant("a static box did not hold one pointer");
        return switch (box.relocations.items[0].target) {
            .allocation => |id| &self.allocations.items[@backingInt(id)].payload,
            .image_block, .frozen_symbol, .procedure, .rc_helper => staticDataInvariant("a static box slot did not point into an allocation"),
        };
    }

    fn evalPackedErasedFn(
        self: *StaticInitializerMachine,
        locals: []const ?*SymbolicValue,
        assign: anytype,
        target_layout: layout.Idx,
    ) MaterializationError!*SymbolicValue {
        if (assign.reuse != .none) {
            staticDataInvariant("erased callable allocation reuse reached closed static initializer");
        }
        const capture = if (assign.capture.get()) |capture_local|
            try self.cloneValueAs(local(locals, capture_local), assign.capture_layout.get() orelse staticDataInvariant("static callable capture has no layout"))
        else
            null;
        var on_drop = assign.on_drop;
        if (assign.frozen_capture_layout.get()) |frozen_layout| {
            if (on_drop == .rc_helper) on_drop.rc_helper.layout_idx = frozen_layout;
        }
        return self.freezeCallable(assign.proc, capture, on_drop, target_layout);
    }

    fn freezeCallable(self: *StaticInitializerMachine, proc: lir.LIR.LirProcSpecId, capture: ?*SymbolicValue, on_drop: lir.LIR.ErasedCallableOnDrop, target_layout: layout.Idx) MaterializationError!*SymbolicValue {
        const capture_size: usize = if (capture) |value| self.layouts().layoutSize(self.layoutValue(value.layout_idx)) else 0;
        // The program's erased callables reserve its capture prefix before
        // their captures, as the code packing one does; the prefix stays
        // zeroed, since a static value is never dropped and nothing reads it.
        const prefix: u32 = self.lowered.lir_result.erased_capture_prefix;
        const capture_offset: u32 = builtins.erased_callable.captureOffset(self.word_size) + prefix;
        const allocation = try self.addAllocation(
            target_layout,
            builtins.erased_callable.payloadSizeFor(self.word_size, prefix + capture_size),
            builtins.erased_callable.payload_alignment,
            builtins.erased_callable.allocation_has_refcounted_children,
            null,
        );
        try allocation.payload.relocations.append(self.allocator(), .{
            .offset = 0,
            .target = .{ .procedure = proc },
            .kind = .function_pointer,
            .callable_capture_offset = capture_offset,
        });
        switch (on_drop) {
            .none => {},
            .rc_helper => |helper| {
                if (self.layouts().rcHelperPlan(helper) == .noop) {
                    staticDataInvariant("static erased callable named a no-op RC helper");
                }
                try allocation.payload.relocations.append(self.allocator(), .{
                    .offset = self.word_size,
                    .target = .{ .rc_helper = helper },
                    .kind = .function_pointer,
                });
                try allocation.payload.relocations.append(self.allocator(), .{
                    .offset = 2 * self.word_size,
                    .target = .{ .rc_helper = .{ .op = .incref, .layout_idx = helper.layout_idx } },
                    .kind = .function_pointer,
                });
            },
        }
        self.writeTargetWord(allocation.payload.bytes, 3 * self.word_size, prefix + capture_size);
        if (capture) |value| try self.copyInto(allocation.payload, capture_offset, value, @intCast(capture_size));
        return try self.pointerValue(target_layout, allocation.id, 0);
    }
};

/// Selects which closed LIR initializers are frozen into static-data exports.
pub const BuildOptions = struct {
    /// Allocate stable addresses for roots that this native session will fill.
    /// These placeholders may only be consumed by the owning evaluator.
    prepare_compile_time_slots: bool = false,
    /// Include host-visible provided constants as well as internal LIR values.
    include_provided_exports: bool = false,
    /// Include every explicitly requested constant initializer under a stable,
    /// host-invisible symbol. This exposes the exact target bytes to compiler
    /// tests and other consumers that requested a constant directly rather
    /// than through a platform-provided export.
    include_requested_exports: bool = false,
};

/// Symbol of requested layout `index`'s value when `include_requested_exports`
/// materializes it: owner `index` past the program's static-data slots.
pub fn requestedValueSymbolName(allocator: Allocator, lowered: *const lir.CheckedPipeline.LoweredProgram, index: usize) Allocator.Error![]u8 {
    return try lir.Program.staticDataSymbolName(allocator, @fromBackingInt(@intCast(requestedOwner(lowered, index))));
}

fn requestedOwner(lowered: *const lir.CheckedPipeline.LoweredProgram, index: usize) u32 {
    return @intCast(lowered.lir_result.static_data_values.items.len + index);
}

/// Build readonly data symbols for internal LIR values and optional provided constants.
pub fn buildStaticData(
    allocator: Allocator,
    modules: ModuleViews,
    lowered: ?*const lir.CheckedPipeline.LoweredProgram,
    target: roc_target.RocTarget,
    options: BuildOptions,
) MaterializationError![]StaticDataExport {
    return buildStaticDataForWidth(allocator, modules, lowered, @import("base").target.TargetUsize.fromPtrBitWidth(target.ptrBitWidth()), options);
}

/// Image materialization depends on the declared pointer width, without
/// inventing an architecture for a portable interpreter image.
pub fn buildStaticDataForWidth(
    allocator: Allocator,
    modules: ModuleViews,
    lowered: ?*const lir.CheckedPipeline.LoweredProgram,
    target_usize: @import("base").target.TargetUsize,
    options: BuildOptions,
) MaterializationError![]StaticDataExport {
    @import("base").dev_diagnostics.countTestWork(.static_data, 1);
    const root = modules.root orelse {
        if (hasProvidedData(modules)) staticDataInvariant("provided data exports require a root checked module");
        if (lowered) |lowered_program| {
            if (lowered_program.lir_result.static_data_values.items.len != 0) {
                staticDataInvariant("internal static data values require a root checked module");
            }
        }
        return try allocator.alloc(StaticDataExport, 0);
    };
    const lowered_program = lowered orelse {
        if (moduleHasProvidedData(root.module)) staticDataInvariant("static data exports require LIR layout output");
        return try allocator.alloc(StaticDataExport, 0);
    };

    var builder = (try StaticDataBuilder.init(allocator, root, modules, lowered_program, target_usize, options)) orelse
        return error.UnsupportedTarget;
    defer builder.deinitScratch();
    return try builder.build();
}

pub fn deinitStaticData(allocator: Allocator, exports: []StaticDataExport) void {
    for (exports) |static_export| {
        allocator.free(static_export.symbol_name);
        allocator.free(static_export.bytes);
        deinitRelocationSlice(allocator, static_export.relocations);
        allocator.free(static_export.relocations);
    }
    allocator.free(exports);
}

/// Copy an already-frozen compilation image without running its initializers.
pub fn cloneStaticData(allocator: Allocator, exports: []const StaticDataExport) Allocator.Error![]StaticDataExport {
    const result = try allocator.alloc(StaticDataExport, exports.len);
    var completed: usize = 0;
    errdefer {
        for (result[0..completed]) |item| {
            allocator.free(item.symbol_name);
            allocator.free(item.bytes);
            deinitRelocationSlice(allocator, item.relocations);
            allocator.free(item.relocations);
        }
        allocator.free(result);
    }
    for (exports, result) |source, *dest| {
        const name = try allocator.dupe(u8, source.symbol_name);
        errdefer allocator.free(name);
        const bytes = try allocator.dupe(u8, source.bytes);
        errdefer allocator.free(bytes);
        const relocations = try allocator.alloc(StaticDataRelocation, source.relocations.len);
        var copied: usize = 0;
        errdefer {
            deinitRelocationSlice(allocator, relocations[0..copied]);
            allocator.free(relocations);
        }
        for (source.relocations, relocations) |relocation, *copy| {
            copy.* = relocation;
            copy.target_symbol_name = try allocator.dupe(u8, relocation.target_symbol_name);
            copy.owns_target_symbol_name = true;
            copied += 1;
        }
        dest.* = source;
        dest.symbol_name = name;
        dest.bytes = bytes;
        dest.relocations = relocations;
        completed += 1;
    }
    return result;
}

fn deinitRelocationSlice(allocator: Allocator, relocations: []const StaticDataRelocation) void {
    for (relocations) |relocation| {
        if (relocation.owns_target_symbol_name) allocator.free(relocation.target_symbol_name);
    }
}

/// Merges the identical nodes of a frozen image. Two non-root symbols with
/// the same bytes, alignment, symbol offset and
/// relocations, relocation targets compared as the nodes they resolve to,
/// become one, and every relocation that named the dropped node names the
/// kept one; merging nodes can make their parents identical, so the merge
/// runs to a fixed point. Two evaluations of one constant expression, such as
/// two `List.repeat` calls with the same arguments, freeze to separate
/// allocations with the same contents, and the image needs only one of them,
/// as a program restored from the constant store already has. Roots keep
/// their own symbols, since their slots address them. Takes ownership of
/// `exports` and returns the compacted image; on failure the image is freed.
pub fn mergeIdenticalNodes(allocator: Allocator, exports: []StaticDataExport) Allocator.Error![]StaticDataExport {
    errdefer deinitStaticData(allocator, exports);
    var merge = try NodeMerge.init(allocator, exports);
    defer merge.deinit();
    try merge.run();
    const canonical = merge.canonical;

    for (exports) |*item| for (@constCast(item.relocations)) |*relocation| {
        if (relocation.target != .data_symbol) continue;
        const target = @backingInt(relocation.target.data_symbol);
        const kept = findKept(canonical, target);
        if (kept == target) continue;
        relocation.target.data_symbol = @fromBackingInt(@intCast(kept));
        if (relocation.owns_target_symbol_name) allocator.free(relocation.target_symbol_name);
        relocation.target_symbol_name = exports[kept].symbol_name;
        relocation.owns_target_symbol_name = false;
    };

    const dense = try allocator.alloc(u32, exports.len);
    defer allocator.free(dense);
    var kept_total: u32 = 0;
    for (canonical, dense, 0..) |kept, *index, position| {
        index.* = kept_total;
        if (kept == position) kept_total += 1;
    }
    const result = try allocator.alloc(StaticDataExport, kept_total);
    var written: usize = 0;
    for (exports, 0..) |item, index| {
        if (canonical[index] != index) {
            allocator.free(item.symbol_name);
            allocator.free(item.bytes);
            deinitRelocationSlice(allocator, item.relocations);
            allocator.free(item.relocations);
            continue;
        }
        for (@constCast(item.relocations)) |*relocation| {
            if (relocation.target != .data_symbol) continue;
            relocation.target.data_symbol = @fromBackingInt(@intCast(dense[@backingInt(relocation.target.data_symbol)]));
        }
        result[written] = item;
        written += 1;
    }
    allocator.free(exports);
    return result;
}

/// The state of `mergeIdenticalNodes`. Every kept mergeable node is listed
/// in the bucket of its current hash, and no two listed nodes are identical.
/// A merge can make only the parents of the dropped node identical to
/// something new, so only they are hashed and compared again: each node's
/// bytes are hashed once, and each merge costs time in proportion to the
/// parents it touches rather than to the whole image.
const NodeMerge = struct {
    const no_edge = std.math.maxInt(u32);

    allocator: Allocator,
    exports: []const StaticDataExport,
    /// The node each node merged into, itself while it is kept. The kept
    /// node of a group of identical nodes is the first of them.
    canonical: []u32,
    /// Each mergeable node's hash over the parts of it no merge changes.
    content_hashes: []u64,
    /// Each kept mergeable node's hash with its relocation targets resolved
    /// to the nodes they are kept as: the key it is listed under.
    hashes: []u64,
    /// The mergeable nodes naming each node, as linked lists of edges, so a
    /// dropped node's parents join its kept node's in constant time.
    first_edge: []u32,
    last_edge: []u32,
    edge_parent: std.ArrayList(u32) = .empty,
    edge_next: std.ArrayList(u32) = .empty,
    /// A bucket also holds nodes that merged or were hashed again since they
    /// were listed; `isListed` skips them.
    buckets: std.AutoHashMapUnmanaged(u64, std.ArrayList(u32)) = .empty,
    /// Kept nodes whose relocation targets merged, to hash and compare again.
    dirty: std.ArrayList(u32) = .empty,
    is_dirty: []bool,

    fn init(allocator: Allocator, exports: []const StaticDataExport) Allocator.Error!NodeMerge {
        const count = exports.len;
        var self: NodeMerge = .{
            .allocator = allocator,
            .exports = exports,
            .canonical = try allocator.alloc(u32, count),
            .content_hashes = &.{},
            .hashes = &.{},
            .first_edge = &.{},
            .last_edge = &.{},
            .is_dirty = &.{},
        };
        errdefer self.deinit();
        self.content_hashes = try allocator.alloc(u64, count);
        self.hashes = try allocator.alloc(u64, count);
        self.first_edge = try allocator.alloc(u32, count);
        self.last_edge = try allocator.alloc(u32, count);
        self.is_dirty = try allocator.alloc(bool, count);
        for (self.canonical, 0..) |*kept, index| kept.* = @intCast(index);
        @memset(self.first_edge, no_edge);
        @memset(self.last_edge, no_edge);
        @memset(self.is_dirty, false);
        for (exports, 0..) |item, parent| {
            if (!isMergeableNode(item)) continue;
            for (item.relocations) |relocation| {
                if (relocation.target != .data_symbol) continue;
                const target = @backingInt(relocation.target.data_symbol);
                const edge: u32 = @intCast(self.edge_parent.items.len);
                try self.edge_parent.append(allocator, @intCast(parent));
                try self.edge_next.append(allocator, no_edge);
                if (self.last_edge[target] == no_edge) self.first_edge[target] = edge else self.edge_next.items[self.last_edge[target]] = edge;
                self.last_edge[target] = edge;
            }
        }
        return self;
    }

    fn deinit(self: *NodeMerge) void {
        const allocator = self.allocator;
        allocator.free(self.canonical);
        allocator.free(self.content_hashes);
        allocator.free(self.hashes);
        allocator.free(self.first_edge);
        allocator.free(self.last_edge);
        allocator.free(self.is_dirty);
        self.edge_parent.deinit(allocator);
        self.edge_next.deinit(allocator);
        var values = self.buckets.valueIterator();
        while (values.next()) |bucket| bucket.deinit(allocator);
        self.buckets.deinit(allocator);
        self.dirty.deinit(allocator);
    }

    fn run(self: *NodeMerge) Allocator.Error!void {
        for (self.exports, 0..) |item, index| {
            if (!isMergeableNode(item)) continue;
            self.content_hashes[index] = nodeContentHash(item);
            self.hashes[index] = self.resolvedHash(@intCast(index));
            try self.place(@intCast(index), false);
        }
        while (self.dirty.pop()) |index| {
            self.is_dirty[index] = false;
            if (self.canonical[index] != index) continue;
            const hash = self.resolvedHash(index);
            const listed = hash == self.hashes[index];
            self.hashes[index] = hash;
            try self.place(index, listed);
        }
    }

    fn resolvedHash(self: *NodeMerge, index: u32) u64 {
        countWork(&work_counts.merge_node_hashes);
        var hasher = std.hash.Wyhash.init(self.content_hashes[index]);
        for (self.exports[index].relocations) |relocation| {
            if (relocation.target != .data_symbol) continue;
            const kept = findKept(self.canonical, @backingInt(relocation.target.data_symbol));
            hasher.update(std.mem.asBytes(&kept));
        }
        return hasher.final();
    }

    fn isListed(self: *const NodeMerge, index: u32, hash: u64) bool {
        return self.canonical[index] == index and self.hashes[index] == hash;
    }

    /// Merge `index` with a listed node identical to it, or else list it,
    /// unless `listed` says it already is.
    fn place(self: *NodeMerge, index: u32, listed: bool) Allocator.Error!void {
        const hash = self.hashes[index];
        const bucket = try self.buckets.getOrPut(self.allocator, hash);
        if (!bucket.found_existing) bucket.value_ptr.* = .empty;
        for (bucket.value_ptr.items) |candidate| {
            if (candidate == index or !self.isListed(candidate, hash)) continue;
            if (!nodesIdentical(self.exports[index], self.exports[candidate], self.canonical)) continue;
            if (candidate < index) {
                try self.mergeInto(index, candidate);
                return;
            }
            try self.mergeInto(candidate, index);
            break;
        }
        if (!listed) try self.buckets.getPtr(hash).?.append(self.allocator, index);
    }

    fn mergeInto(self: *NodeMerge, dropped: u32, kept: u32) Allocator.Error!void {
        self.canonical[dropped] = kept;
        var edge = self.first_edge[dropped];
        while (edge != no_edge) : (edge = self.edge_next.items[edge]) {
            const parent = self.edge_parent.items[edge];
            if (self.is_dirty[parent] or self.canonical[parent] != parent) continue;
            self.is_dirty[parent] = true;
            try self.dirty.append(self.allocator, parent);
        }
        if (self.first_edge[dropped] == no_edge) return;
        if (self.last_edge[kept] == no_edge) self.first_edge[kept] = self.first_edge[dropped] else self.edge_next.items[self.last_edge[kept]] = self.first_edge[dropped];
        self.last_edge[kept] = self.last_edge[dropped];
        self.first_edge[dropped] = no_edge;
        self.last_edge[dropped] = no_edge;
    }
};

/// Whether a symbol is a node the merge may drop: not a root, whose slot
/// addresses it, and not host-visible, whose name is part of the ABI.
fn isMergeableNode(item: StaticDataExport) bool {
    return item.value_id == null and !item.is_exported;
}

/// The node `index` is kept as, shortening the path there for later lookups.
fn findKept(canonical: []u32, index: u32) u32 {
    var kept = index;
    while (canonical[kept] != kept) kept = canonical[kept];
    var current = index;
    while (canonical[current] != kept) {
        const next = canonical[current];
        canonical[current] = kept;
        current = next;
    }
    return kept;
}

/// A hash of what `nodesIdentical` compares that no merge changes: every
/// relocation target but the nodes it names, which `NodeMerge` hashes on top
/// as the nodes they are kept as.
fn nodeContentHash(item: StaticDataExport) u64 {
    countWork(&work_counts.merge_node_hashes);
    var hasher = std.hash.Wyhash.init(0);
    hasher.update(item.bytes);
    hasher.update(std.mem.asBytes(&item.alignment));
    hasher.update(std.mem.asBytes(&item.symbol_offset));
    for (item.relocations) |relocation| {
        hasher.update(std.mem.asBytes(&relocation.offset));
        hasher.update(std.mem.asBytes(&relocation.addend));
        switch (relocation.target) {
            .named => hasher.update(relocation.target_symbol_name),
            .data_symbol => hasher.update(&.{0}),
        }
    }
    return hasher.final();
}

fn nodesIdentical(a: StaticDataExport, b: StaticDataExport, canonical: []u32) bool {
    if (a.alignment != b.alignment or a.symbol_offset != b.symbol_offset or a.is_global != b.is_global) return false;
    if (!std.mem.eql(u8, a.bytes, b.bytes)) return false;
    if (a.relocations.len != b.relocations.len) return false;
    for (a.relocations, b.relocations) |x, y| {
        if (x.offset != y.offset or x.addend != y.addend or x.kind != y.kind) return false;
        if (!std.meta.eql(x.callable_capture_offset, y.callable_capture_offset)) return false;
        if (!std.meta.eql(x.procedure, y.procedure) or !std.meta.eql(x.rc_helper, y.rc_helper)) return false;
        if (std.meta.activeTag(x.target) != std.meta.activeTag(y.target)) return false;
        switch (x.target) {
            .named => if (!std.mem.eql(u8, x.target_symbol_name, y.target_symbol_name)) return false,
            .data_symbol => |symbol| if (findKept(canonical, @backingInt(symbol)) != findKept(canonical, @backingInt(y.target.data_symbol))) return false,
        }
    }
    return true;
}

test "identical frozen nodes merge to a fixed point and roots keep their symbols" {
    const allocator = std.testing.allocator;
    const relocation_to = struct {
        fn at(symbol: u32, name: []const u8) [1]StaticDataRelocation {
            return .{.{ .offset = 0, .target_symbol_name = name, .target = .{ .data_symbol = @fromBackingInt(@intCast(symbol)) }, .addend = 8 }};
        }
    };
    // Two roots, each with a backing whose one pointer names an inner node;
    // the inner nodes are identical, so after they merge the backings are.
    const owned = try cloneStaticData(allocator, &.{
        .{ .symbol_name = "root_a", .bytes = &.{ 0, 0, 0, 0, 0, 0, 0, 0 }, .alignment = 8, .is_exported = false, .relocations = &relocation_to.at(1, "backing_a") },
        .{ .symbol_name = "backing_a", .bytes = &.{ 0, 0, 0, 0, 0, 0, 0, 0 }, .alignment = 8, .is_exported = false, .relocations = &relocation_to.at(2, "inner_a") },
        .{ .symbol_name = "inner_a", .bytes = "same", .alignment = 1, .is_exported = false },
        .{ .symbol_name = "root_b", .bytes = &.{ 0, 0, 0, 0, 0, 0, 0, 0 }, .alignment = 8, .is_exported = false, .relocations = &relocation_to.at(4, "backing_b") },
        .{ .symbol_name = "backing_b", .bytes = &.{ 0, 0, 0, 0, 0, 0, 0, 0 }, .alignment = 8, .is_exported = false, .relocations = &relocation_to.at(5, "inner_b") },
        .{ .symbol_name = "inner_b", .bytes = "same", .alignment = 1, .is_exported = false },
        .{ .symbol_name = "other", .bytes = "else", .alignment = 1, .is_exported = false },
    });
    // The fixture's slot table names its roots; value IDs are slot indices.
    const root_symbols = [_]usize{ 0, 3 };
    for (root_symbols, 0..) |symbol, slot| owned[symbol].value_id = @fromBackingInt(@intCast(slot));
    const merged = try mergeIdenticalNodes(allocator, owned);
    defer deinitStaticData(allocator, merged);
    try std.testing.expectEqual(@as(usize, 5), merged.len);
    try std.testing.expectEqualStrings("root_a", merged[0].symbol_name);
    try std.testing.expectEqualStrings("backing_a", merged[1].symbol_name);
    try std.testing.expectEqualStrings("inner_a", merged[2].symbol_name);
    try std.testing.expectEqualStrings("root_b", merged[3].symbol_name);
    try std.testing.expectEqualStrings("other", merged[4].symbol_name);
    // Both roots name the one backing, which names the one inner node.
    try std.testing.expectEqual(@as(u32, 1), @backingInt(merged[0].relocations[0].target.data_symbol));
    try std.testing.expectEqual(@as(u32, 1), @backingInt(merged[3].relocations[0].target.data_symbol));
    try std.testing.expectEqualStrings("backing_a", merged[3].relocations[0].target_symbol_name);
    try std.testing.expectEqual(@as(u32, 2), @backingInt(merged[1].relocations[0].target.data_symbol));
    try std.testing.expectEqual(@as(i64, 8), merged[3].relocations[0].addend);
}

test "frozen nodes with different contents or different targets stay separate" {
    const allocator = std.testing.allocator;
    const owned = try cloneStaticData(allocator, &.{
        .{ .symbol_name = "root", .bytes = "same", .alignment = 1, .is_exported = false },
        .{ .symbol_name = "same_as_root", .bytes = "same", .alignment = 1, .is_exported = false },
        .{ .symbol_name = "points_a", .bytes = &.{ 0, 0, 0, 0, 0, 0, 0, 0 }, .alignment = 8, .is_exported = false, .relocations = &.{.{ .offset = 0, .target_symbol_name = "a", .target = .{ .data_symbol = @fromBackingInt(@intCast(4)) } }} },
        .{ .symbol_name = "points_b", .bytes = &.{ 0, 0, 0, 0, 0, 0, 0, 0 }, .alignment = 8, .is_exported = false, .relocations = &.{.{ .offset = 0, .target_symbol_name = "b", .target = .{ .data_symbol = @fromBackingInt(@intCast(5)) } }} },
        .{ .symbol_name = "a", .bytes = "a", .alignment = 1, .is_exported = false },
        .{ .symbol_name = "b", .bytes = "b", .alignment = 1, .is_exported = false },
        .{ .symbol_name = "wider", .bytes = "a", .alignment = 2, .is_exported = false },
    });
    // The fixture's slot table names its roots; value IDs are slot indices.
    const root_symbols = [_]usize{0};
    for (root_symbols, 0..) |symbol, slot| owned[symbol].value_id = @fromBackingInt(@intCast(slot));
    const merged = try mergeIdenticalNodes(allocator, owned);
    defer deinitStaticData(allocator, merged);
    // A root never merges, even with a node of the same bytes; nodes whose
    // pointers name different nodes differ; alignment is part of identity.
    try std.testing.expectEqual(@as(usize, 7), merged.len);
    try std.testing.expectEqual(@as(u32, 4), @backingInt(merged[2].relocations[0].target.data_symbol));
    try std.testing.expectEqual(@as(u32, 5), @backingInt(merged[3].relocations[0].target.data_symbol));
}

test "merging a large image keeps distinct nodes and folds every copy into its first" {
    // Each pass compares a node only with earlier nodes of its hash; a pass
    // comparing every pair of nodes is quadratic, which at this size runs
    // for minutes.
    const allocator = std.testing.allocator;
    var arena = std.heap.ArenaAllocator.init(allocator);
    defer arena.deinit();
    const distinct = 100_000;
    const nodes = try arena.allocator().alloc(StaticDataExport, 2 * distinct + 1);
    // A root whose pointers name the copies, then distinct nodes, then one
    // copy of each distinct node.
    const root_relocations = try arena.allocator().alloc(StaticDataRelocation, distinct);
    for (root_relocations, 0..) |*relocation, index| {
        relocation.* = .{ .offset = index * 8, .target_symbol_name = "copy", .target = .{ .data_symbol = @fromBackingInt(@intCast(1 + distinct + index)) } };
    }
    nodes[0] = .{ .symbol_name = "root", .bytes = try arena.allocator().alloc(u8, distinct * 8), .alignment = 8, .is_exported = true, .relocations = root_relocations };
    @memset(@constCast(nodes[0].bytes), 0);
    for (0..distinct) |index| {
        const bytes = try std.fmt.allocPrint(arena.allocator(), "{d}", .{index});
        nodes[1 + index] = .{ .symbol_name = try std.fmt.allocPrint(arena.allocator(), "node_{d}", .{index}), .bytes = bytes, .alignment = 1, .is_exported = false };
        nodes[1 + distinct + index] = .{ .symbol_name = try std.fmt.allocPrint(arena.allocator(), "copy_{d}", .{index}), .bytes = bytes, .alignment = 1, .is_exported = false };
    }
    const owned = try cloneStaticData(allocator, nodes);
    const merged = try mergeIdenticalNodes(allocator, owned);
    defer deinitStaticData(allocator, merged);
    try std.testing.expectEqual(@as(usize, 1 + distinct), merged.len);
    for (merged[0].relocations, 0..) |relocation, index| {
        try std.testing.expectEqual(@as(u32, @intCast(1 + index)), @backingInt(relocation.target.data_symbol));
    }
}

/// Whether three counts measured at sizes growing by the same factor twice
/// grow no faster than the size: the second increase is at most the factor
/// times the first, plus the count at the smallest size for fixed costs.
fn expectGrowsLinearly(name: []const u8, sizes: [3]usize, counts: [3]u64) error{TestUnexpectedResult}!void {
    const first_increase = counts[1] -| counts[0];
    const second_increase = counts[2] -| counts[1];
    const factor = (sizes[2] - sizes[1]) / (sizes[1] - sizes[0]);
    if (second_increase > factor * first_increase + counts[0]) {
        std.debug.print("{s} at sizes {any}: {any}\n", .{ name, sizes, counts });
        return error.TestUnexpectedResult;
    }
}

fn emptyLoweredProgramForTest(width: @import("base").target.TargetUsize) Allocator.Error!lir.CheckedPipeline.LoweredProgram {
    return .{
        .lir_result = try lir.Program.Result.init(std.testing.allocator, width),
        .main_proc = null,
        .target_usize = width,
        .runtime_value_schemas = lir.CheckedPipeline.RuntimeValueSchemaStore.init(std.testing.allocator),
    };
}

// repro for https://github.com/roc-lang/roc/issues/13531
test "evaluating a list of unevaluated parts checks each part a constant number of times" {
    if (builtin.mode != .debug) return;
    const allocator = std.testing.allocator;
    const lengths = [_]usize{ 16, 32, 64 };
    var checks: [lengths.len]u64 = undefined;
    for (lengths, &checks) |length, *count| {
        var lowered = try emptyLoweredProgramForTest(.u64);
        defer lowered.deinit();
        const program = &lowered.lir_result;
        const list_layout = try program.layouts.insertList(.opaque_ptr);
        var words: [64]lir.LIR.StaticDataId = undefined;
        for (words[0..length], 0..) |*word, i| word.* = try addCompletedValueForTest(program, .opaque_ptr, .{ .word = i }, &.{});
        const list = try addCompletedValueForTest(program, list_layout, .{ .list = length }, words[0..length]);

        var machine = try StaticInitializerMachine.init(allocator, &lowered, .{}, .u64);
        defer machine.deinit();
        const before = work_counts.static_dependency_checks;
        _ = try machine.evaluateStatic(list);
        count.* = work_counts.static_dependency_checks - before;
        for (words[0..length]) |word| try std.testing.expect(machine.static_roots[@backingInt(word)] != null);
    }
    try expectGrowsLinearly("static dependency checks of list parts", lengths, checks);
}

// repro for https://github.com/roc-lang/roc/issues/13531
test "evaluating an initializer that reads unevaluated values walks each statement a constant number of times" {
    if (builtin.mode != .debug) return;
    const allocator = std.testing.allocator;
    const reads = [_]usize{ 16, 32, 64 };
    var checks: [reads.len]u64 = undefined;
    for (reads, &checks) |read_count, *count| {
        var lowered = try emptyLoweredProgramForTest(.u64);
        defer lowered.deinit();
        const program = &lowered.lir_result;

        // The initializer reads `read_count` word values in turn, each one
        // evaluated only when the initializer first needs it, and returns
        // the last.
        var words: [64]lir.LIR.StaticDataId = undefined;
        var locals: [64]lir.LIR.LocalId = undefined;
        for (0..read_count) |i| {
            words[i] = try addCompletedValueForTest(program, .opaque_ptr, .{ .word = i }, &.{});
            locals[i] = try program.store.addLocal(.{ .layout_idx = .opaque_ptr });
        }
        var body = try program.store.addCFStmt(.{ .ret = .{ .value = locals[read_count - 1] } }, .test_fixture);
        var i = read_count;
        while (i > 0) {
            i -= 1;
            body = try program.store.addCFStmt(.{ .assign_literal = .{
                .target = locals[i],
                .value = .{ .static_data = .{ .id = words[i] } },
                .next = body,
            } }, .test_fixture);
        }
        const initializer = try program.store.addProcSpec(.{
            .identity = lir.LIR.ProcIdentity.forTest(0),
            .name = program.store.freshSyntheticSymbol(),
            .args = .empty(),
            .frame_locals = try program.store.addLocalSpan(locals[0..read_count]),
            .join_points = .empty(),
            .body = .some(body),
            .ret_layout = .opaque_ptr,
            .abi = .roc,
            .is_static_initializer = true,
        }, .none);
        const root: lir.LIR.StaticDataId = @fromBackingInt(@intCast(program.static_data_values.items.len));
        try program.static_data_values.append(allocator, .{
            .initializer = .some(initializer),
            .layout_idx = .opaque_ptr,
        });

        var machine = try StaticInitializerMachine.init(allocator, &lowered, .{}, .u64);
        defer machine.deinit();
        const before = work_counts.static_dependency_checks;
        _ = try machine.evaluateStatic(root);
        count.* = work_counts.static_dependency_checks - before;
        for (words[0..read_count]) |word| try std.testing.expect(machine.static_roots[@backingInt(word)] != null);
    }
    try expectGrowsLinearly("static dependency checks of initializer statements", reads, checks);
}

// repro for https://github.com/roc-lang/roc/issues/13531
test "merging two identical chains hashes each node a constant number of times" {
    if (builtin.mode != .debug) return;
    const allocator = std.testing.allocator;
    const depths = [_]usize{ 16, 32, 64 };
    var hashes: [depths.len]u64 = undefined;
    for (depths, &hashes) |depth, *count| {
        var arena = std.heap.ArenaAllocator.init(allocator);
        defer arena.deinit();
        const nodes_per_chain = depth + 2;
        const nodes = try arena.allocator().alloc(StaticDataExport, 2 * nodes_per_chain);
        // Each chain is a root naming its top node, which names the next one
        // down, ending in a leaf; the two chains are copies of each other.
        for (0..2) |chain| {
            const first = chain * nodes_per_chain;
            for (0..nodes_per_chain) |position| {
                const index = first + position;
                const is_leaf = position == nodes_per_chain - 1;
                const relocations: []const StaticDataRelocation = if (is_leaf) &.{} else blk: {
                    const relocation = try arena.allocator().alloc(StaticDataRelocation, 1);
                    relocation[0] = .{ .offset = 0, .target_symbol_name = "next", .target = .{ .data_symbol = @fromBackingInt(@intCast(index + 1)) } };
                    break :blk relocation;
                };
                nodes[index] = .{
                    .symbol_name = try std.fmt.allocPrint(arena.allocator(), "chain_{d}_{d}", .{ chain, position }),
                    .bytes = if (is_leaf) "leaf" else &.{ 0, 0, 0, 0, 0, 0, 0, 0 },
                    .alignment = 8,
                    .is_exported = false,
                    .relocations = relocations,
                };
            }
            nodes[first].value_id = @fromBackingInt(@intCast(chain));
        }
        const owned = try cloneStaticData(allocator, nodes);
        const before = work_counts.merge_node_hashes;
        const merged = try mergeIdenticalNodes(allocator, owned);
        defer deinitStaticData(allocator, merged);
        count.* = work_counts.merge_node_hashes - before;

        // The two roots stay, and both name the first chain's top node.
        try std.testing.expectEqual(nodes_per_chain + 1, merged.len);
        try std.testing.expectEqual(@as(u32, 1), @backingInt(merged[0].relocations[0].target.data_symbol));
        try std.testing.expectEqual(@as(u32, 1), @backingInt(merged[nodes_per_chain].relocations[0].target.data_symbol));
    }
    try expectGrowsLinearly("merge node hashes", depths, hashes);
}

const StaticDataBuilder = struct {
    allocator: Allocator,
    root: Checked.LoweringModuleView,
    lowered: *const lir.CheckedPipeline.LoweredProgram,
    target_usize: @import("base").target.TargetUsize,
    word_size: u32,
    nodes: std.ArrayList(StaticDataExport),
    initializer_machine: StaticInitializerMachine,
    frozen_allocations: collections.DenseMap(SymbolicAllocationId, PointerTarget),
    /// The node of each image block (`StaticInitializerMachine.image_blocks`)
    /// already emitted.
    frozen_image_blocks: std.AutoHashMapUnmanaged(u32, PointerTarget) = .empty,
    /// The value whose allocations are being frozen, which names them: a
    /// static-data slot, or past the slots a requested value and then a
    /// provided value (design.md, "Object Symbol Names").
    owner: u32,
    /// Index of the owner's next frozen allocation; its value is node 0.
    owner_node: u32,
    procedure_names: collections.DenseMap(lir.LIR.LirProcSpecId, []u8),
    helper_names: std.AutoHashMap(layout.RcHelperKey, []u8),
    include_provided_exports: bool,
    prepare_compile_time_slots: bool,
    include_requested_exports: bool,

    fn init(
        allocator: Allocator,
        root: Checked.LoweringModuleView,
        modules: ModuleViews,
        lowered: *const lir.CheckedPipeline.LoweredProgram,
        target_usize: @import("base").target.TargetUsize,
        options: BuildOptions,
    ) MaterializationError!?StaticDataBuilder {
        return .{
            .allocator = allocator,
            .root = root,
            .lowered = lowered,
            .target_usize = target_usize,
            .word_size = target_usize.size(),
            .nodes = .empty,
            .initializer_machine = try StaticInitializerMachine.init(allocator, lowered, modules, target_usize),
            .frozen_allocations = collections.DenseMap(SymbolicAllocationId, PointerTarget).init(allocator),
            .owner = 0,
            .owner_node = 1,
            .procedure_names = .init(allocator),
            .helper_names = .init(allocator),
            .include_provided_exports = options.include_provided_exports,
            .prepare_compile_time_slots = options.prepare_compile_time_slots,
            .include_requested_exports = options.include_requested_exports,
        };
    }

    fn deinitScratch(self: *StaticDataBuilder) void {
        self.initializer_machine.deinit();
        self.frozen_allocations.deinit();
        self.frozen_image_blocks.deinit(self.allocator);
        // The first relocation to each function owns its cached name.
        self.procedure_names.deinit();
        self.helper_names.deinit();
    }

    fn build(self: *StaticDataBuilder) MaterializationError![]StaticDataExport {
        errdefer self.deinitNodes();

        if (self.lowered.frozen_static_data) |frozen| {
            const cloned = try cloneStaticData(self.allocator, frozen.exports);
            errdefer deinitStaticData(self.allocator, cloned);
            // The independently emitted code object references LIR value
            // slots by symbol, and the nodes their images point at through
            // relocated constants. Every symbol has global linker binding
            // even when the value is private to the Roc program's host ABI.
            for (cloned) |*item| item.is_global = true;
            try self.nodes.appendSlice(self.allocator, cloned);
            self.allocator.free(cloned);
        }
        if (self.include_provided_exports) try self.buildProvidedExports();
        if (self.include_requested_exports) try self.buildRequestedExports();
        try self.buildInternalStaticValues();

        return try self.nodes.toOwnedSlice(self.allocator);
    }

    fn buildRequestedExports(self: *StaticDataBuilder) MaterializationError!void {
        for (self.lowered.lir_result.requested_layouts.items, 0..) |request, index| {
            const initializer = request.initializer.get() orelse continue;
            if (request.const_locator == null) continue;

            self.beginOwner(requestedOwner(self.lowered, index));
            const symbol_name = try requestedValueSymbolName(self.allocator, self.lowered, index);
            errdefer self.allocator.free(symbol_name);
            const value = try self.initializer_machine.evaluateProc(initializer);
            if (value.layout_idx != request.layout_idx) {
                staticDataInvariant("requested static initializer return layout differed from requested layout");
            }
            const materialized = try self.freezeValue(value);
            errdefer self.deinitMaterialized(materialized);

            try self.nodes.append(self.allocator, .{
                .symbol_name = symbol_name,
                .bytes = materialized.bytes,
                .alignment = materialized.alignment,
                .is_global = true,
                .is_exported = false,
                .relocations = materialized.relocations,
            });
        }
    }

    fn buildProvidedExports(self: *StaticDataBuilder) MaterializationError!void {
        for (self.root.module.provided_exports.exports.items(), 0..) |provided, provided_index| {
            const data = switch (provided) {
                .data => |data| data,
                .procedure, .checked_error => continue,
            };
            self.beginOwner(self.providedOwner(provided_index));

            const request = self.requestedLayout(data.const_ref);
            const initializer = request.initializer.get() orelse
                staticDataInvariant("provided static data export had no closed LIR initializer");
            const entrypoint_name = self.root.module.canonical_names.externalSymbolNameText(data.ffi_symbol);
            const symbol_name = try self.allocator.dupe(u8, entrypoint_name);
            errdefer self.allocator.free(symbol_name);

            const value = try self.initializer_machine.evaluateProc(initializer);
            if (value.layout_idx != request.layout_idx) {
                staticDataInvariant("provided static initializer return layout differed from requested layout");
            }
            const materialized = try self.freezeValue(value);
            errdefer self.deinitMaterialized(materialized);

            try self.nodes.append(self.allocator, .{
                .symbol_name = symbol_name,
                .bytes = materialized.bytes,
                .alignment = materialized.alignment,
                .is_global = true,
                .is_exported = true,
                .relocations = materialized.relocations,
            });
        }
    }

    fn buildInternalStaticValues(self: *StaticDataBuilder) MaterializationError!void {
        for (0..self.lowered.lir_result.static_data_values.items.len) |index| {
            if (self.initializer_machine.frozen_roots.isPresent(index)) continue;
            const static_data_id: lir.LIR.StaticDataId = @fromBackingInt(@intCast(@as(u32, @intCast(index))));
            const symbol_name = try lir.Program.staticDataSymbolName(self.allocator, static_data_id);
            errdefer self.allocator.free(symbol_name);

            const entry = self.lowered.lir_result.static_data_values.items[index];
            if (entry.compile_time_root != null and self.prepare_compile_time_slots) {
                const value_layout = entry.layout_idx;
                const size_align = self.lowered.lir_result.layouts.layoutSizeAlign(self.layoutValue(value_layout));
                const bytes = try self.allocator.alloc(u8, size_align.size);
                errdefer self.allocator.free(bytes);
                @memset(bytes, 0);
                try self.nodes.append(self.allocator, .{
                    .symbol_name = symbol_name,
                    .value_id = static_data_id,
                    .bytes = bytes,
                    .alignment = @intCast(size_align.alignment.toByteUnits()),
                    .is_global = true,
                    .is_exported = false,
                });
                continue;
            }

            const initialized = try self.initializer_machine.evaluateStatic(static_data_id);
            self.beginOwner(@intCast(index));
            const materialized = try self.freezeValue(initialized);
            errdefer self.deinitMaterialized(materialized);

            try self.nodes.append(self.allocator, .{
                .symbol_name = symbol_name,
                .value_id = static_data_id,
                .bytes = materialized.bytes,
                .alignment = materialized.alignment,
                .is_global = true,
                .is_exported = false,
                .relocations = materialized.relocations,
            });
        }
    }

    /// Name the allocations frozen from here on after `owner`.
    fn beginOwner(self: *StaticDataBuilder, owner: u32) void {
        self.owner = owner;
        self.owner_node = 1;
    }

    /// Owner number of provided export `index`: past every requested layout.
    fn providedOwner(self: *const StaticDataBuilder, index: usize) u32 {
        return @intCast(self.lowered.lir_result.static_data_values.items.len + self.lowered.lir_result.requested_layouts.items.len + index);
    }

    fn requestedLayout(self: *StaticDataBuilder, const_locator: CheckedModule.ConstLocator) lir.Program.RequestedLayout {
        for (self.lowered.lir_result.requested_layouts.items) |request| {
            const request_locator = request.const_locator orelse continue;
            if (std.meta.eql(request_locator, const_locator) and request.initializer != .none) return request;
        }
        staticDataInvariant("provided data export had no initialized LIR layout request");
    }

    fn freezeValue(
        self: *StaticDataBuilder,
        value: *const SymbolicValue,
    ) MaterializationError!MaterializedValue {
        const bytes = try self.allocator.dupe(u8, value.bytes);
        errdefer self.allocator.free(bytes);
        const relocations = try self.freezeRelocations(value.relocations.items);
        errdefer {
            deinitRelocationSlice(self.allocator, relocations);
            self.allocator.free(relocations);
        }
        const alignment: u32 = @intCast(self.layoutValue(value.layout_idx).alignment(self.target_usize).toByteUnits());
        return .{
            .bytes = bytes,
            .alignment = alignment,
            .relocations = relocations,
        };
    }

    /// A relocation list being frozen: the root value's, or a reserved
    /// allocation node's, whose relocations are offset past its header.
    const FreezeFrame = struct {
        symbolic: []const SymbolicRelocation,
        result: []StaticDataRelocation,
        written: usize = 0,
        /// The node whose relocations these are, and its data offset.
        node: ?struct { index: usize, data_offset: u32 } = null,
    };

    /// Freeze a relocation list. Each allocation it reaches is reserved as
    /// a node when first reached and its own relocations are frozen before
    /// the list continues, on an explicit frame stack.
    fn freezeRelocations(
        self: *StaticDataBuilder,
        root: []const SymbolicRelocation,
    ) MaterializationError![]StaticDataRelocation {
        var frames: std.ArrayList(FreezeFrame) = .empty;
        defer frames.deinit(self.allocator);
        errdefer for (frames.items) |frame| {
            deinitRelocationSlice(self.allocator, frame.result[0..frame.written]);
            self.allocator.free(frame.result);
        };
        {
            const result = try self.allocator.alloc(StaticDataRelocation, root.len);
            errdefer self.allocator.free(result);
            try frames.append(self.allocator, .{ .symbolic = root, .result = result });
        }
        while (true) {
            const frame = &frames.items[frames.items.len - 1];
            if (frame.written < frame.symbolic.len) {
                const source = frame.symbolic[frame.written];
                const reserved = try self.freezeRelocation(source, &frame.result[frame.written]);
                frame.written += 1;
                if (reserved) |allocation| {
                    const result = try self.allocator.alloc(StaticDataRelocation, allocation.relocations.len);
                    errdefer self.allocator.free(result);
                    try frames.append(self.allocator, .{
                        .symbolic = allocation.relocations,
                        .result = result,
                        .node = .{ .index = allocation.node_index, .data_offset = allocation.data_offset },
                    });
                }
                continue;
            }
            const finished = frames.pop().?;
            const node = finished.node orelse return finished.result;
            for (finished.result) |*relocation| relocation.offset += node.data_offset;
            self.allocator.free(self.nodes.items[node.index].relocations);
            self.nodes.items[node.index].relocations = finished.result;
        }
    }

    /// An allocation reserved as a node whose relocations are still to
    /// freeze.
    const ReservedAllocation = struct {
        node_index: usize,
        data_offset: u32,
        relocations: []const SymbolicRelocation,
    };

    /// Freeze one relocation into `dest`, reserving the allocation it
    /// targets when that is not frozen yet.
    fn freezeRelocation(
        self: *StaticDataBuilder,
        source: SymbolicRelocation,
        dest: *StaticDataRelocation,
    ) MaterializationError!?ReservedAllocation {
        switch (source.target) {
            .frozen_symbol => |symbol| {
                const target = self.nodes.items[@backingInt(symbol)];
                dest.* = .{
                    .offset = source.offset,
                    .target_symbol_name = target.symbol_name,
                    .target = .{ .data_symbol = symbol },
                    .addend = source.addend,
                    .kind = source.kind,
                    .callable_capture_offset = .of(source.callable_capture_offset),
                };
                return null;
            },
            .image_block => |block| {
                const target = self.frozen_image_blocks.get(block) orelse try self.emitImageBlock(block);
                dest.* = .{
                    .offset = source.offset,
                    .target_symbol_name = target.symbol_name,
                    .target = .{ .data_symbol = target.symbol },
                    .addend = target.addend + source.addend,
                    .kind = source.kind,
                    .callable_capture_offset = .of(source.callable_capture_offset),
                };
                return null;
            },
            .allocation => |allocation| {
                var reserved: ?ReservedAllocation = null;
                const target = self.frozen_allocations.get(allocation) orelse blk: {
                    reserved = try self.reserveAllocation(allocation);
                    break :blk self.frozen_allocations.get(allocation).?;
                };
                dest.* = .{
                    .offset = source.offset,
                    .target_symbol_name = target.symbol_name,
                    .target = .{ .data_symbol = target.symbol },
                    .addend = target.addend + source.addend,
                    .kind = source.kind,
                    .callable_capture_offset = .of(source.callable_capture_offset),
                };
                return reserved;
            },
            .procedure => |proc_id| {
                const cached_name = self.procedure_names.get(proc_id);
                const name = cached_name orelse try procSymbolName(self.allocator, self.lowered.lir_result.store.getProcSpecImmediate(proc_id).identity);
                errdefer if (cached_name == null) self.allocator.free(name);
                if (cached_name == null) try self.procedure_names.put(proc_id, name);
                dest.* = .{
                    .offset = source.offset,
                    .target_symbol_name = name,
                    .addend = source.addend,
                    .kind = .function_pointer,
                    .callable_capture_offset = .of(source.callable_capture_offset),
                    .procedure = .some(proc_id),
                    .owns_target_symbol_name = cached_name == null,
                };
                return null;
            },
            .rc_helper => |helper| {
                const cached_name = self.helper_names.get(helper);
                const name = cached_name orelse try atomicRcHelperSymbolName(self.allocator, &self.lowered.lir_result.layouts, helper);
                errdefer if (cached_name == null) self.allocator.free(name);
                if (cached_name == null) try self.helper_names.put(helper, name);
                dest.* = .{
                    .offset = source.offset,
                    .target_symbol_name = name,
                    .addend = source.addend,
                    .kind = .function_pointer,
                    .callable_capture_offset = .of(source.callable_capture_offset),
                    .rc_helper = helper,
                    .owns_target_symbol_name = cached_name == null,
                };
                return null;
            },
        }
    }

    /// Emit image block `block` as one node named by the image's digest
    /// (`lir.Program.poolImageSymbolName`): its bytes, with every pointer
    /// word relocated to the node itself at the offset the word holds. Its
    /// allocations' static headers are already in the block.
    fn emitImageBlock(self: *StaticDataBuilder, block: u32) MaterializationError!PointerTarget {
        const image = self.initializer_machine.image_blocks.items[block];
        const symbol_name = try lir.Program.poolImageSymbolName(self.allocator, image.digest);
        var node_appended = false;
        errdefer if (!node_appended) self.allocator.free(symbol_name);
        const bytes = try self.allocator.dupe(u8, image.bytes);
        errdefer if (!node_appended) self.allocator.free(bytes);
        const relocations = try self.allocator.alloc(StaticDataRelocation, image.pointers.len);
        errdefer if (!node_appended) self.allocator.free(relocations);
        const node_index = self.nodes.items.len;
        for (image.pointers, relocations) |offset, *relocation| {
            const addend = std.mem.readInt(u64, bytes[offset..][0..8], .little);
            std.mem.writeInt(u64, bytes[offset..][0..8], 0, .little);
            relocation.* = .{
                .offset = offset,
                .target_symbol_name = symbol_name,
                .target = .{ .data_symbol = @fromBackingInt(@intCast(node_index)) },
                .addend = @intCast(addend),
            };
        }
        try self.nodes.append(self.allocator, .{
            .symbol_name = symbol_name,
            .bytes = bytes,
            .alignment = @max(image.alignment, self.word_size),
            .is_global = false,
            .is_exported = false,
            .pool_image = true,
            .relocations = relocations,
        });
        node_appended = true;
        const target = PointerTarget{ .symbol = @fromBackingInt(@intCast(node_index)), .symbol_name = symbol_name, .addend = 0 };
        try self.frozen_image_blocks.put(self.allocator, block, target);
        return target;
    }

    /// Reserve an allocation's node and symbol before its relocations are
    /// frozen, so the target-memory graph can represent recursive
    /// allocation cycles without reconstructing or breaking them.
    fn reserveAllocation(
        self: *StaticDataBuilder,
        id: SymbolicAllocationId,
    ) MaterializationError!ReservedAllocation {
        const raw = @backingInt(id);
        if (raw >= self.initializer_machine.allocations.items.len) {
            staticDataInvariant("static initializer relocation referenced an unknown allocation");
        }
        const allocation = self.initializer_machine.allocations.items[raw];

        const symbol_name = try lir.Program.staticDataNodeSymbolName(self.allocator, self.owner, self.owner_node);
        var node_appended = false;
        errdefer if (!node_appended) self.allocator.free(symbol_name);
        self.owner_node += 1;
        const data_offset = allocation.data_offset;
        if (builtin.mode == .debug) std.debug.assert(data_offset == staticDataPtrOffset(self.word_size, allocation.alignment, allocation.contains_refcounted));
        // The node takes the allocation's buffer, whose header bytes are
        // still zero; the payload is frozen where it was computed.
        const bytes = allocation.node orelse staticDataInvariant("a static allocation was frozen twice");
        if (builtin.mode == .debug) std.debug.assert(self.allocator.ptr == self.initializer_machine.arena.child_allocator.ptr);
        allocation.node = null;
        errdefer if (!node_appended) self.allocator.free(bytes);
        if (allocation.contains_refcounted) {
            self.writeTargetWord(
                bytes,
                data_offset - self.word_size * 2,
                if (allocation.list_element_count) |count| @intCast(count) else 0,
            );
        }
        self.writeTargetSignedWord(bytes, data_offset - self.word_size, 0);
        const empty_relocations = try self.allocator.alloc(StaticDataRelocation, 0);
        errdefer if (!node_appended) self.allocator.free(empty_relocations);
        const node_index = self.nodes.items.len;
        try self.nodes.append(self.allocator, .{
            .symbol_name = symbol_name,
            .bytes = bytes,
            .alignment = @max(allocation.alignment, self.word_size),
            .is_global = false,
            .is_exported = false,
            .relocations = empty_relocations,
        });
        node_appended = true;
        const target = PointerTarget{
            .symbol = @fromBackingInt(@intCast(node_index)),
            .symbol_name = symbol_name,
            .addend = @intCast(data_offset),
        };
        try self.frozen_allocations.put(id, target);
        return .{
            .node_index = node_index,
            .data_offset = data_offset,
            .relocations = allocation.payload.relocations.items,
        };
    }

    fn deinitNodes(self: *StaticDataBuilder) void {
        for (self.nodes.items) |node| {
            self.allocator.free(node.symbol_name);
            self.allocator.free(node.bytes);
            deinitRelocationSlice(self.allocator, node.relocations);
            self.allocator.free(node.relocations);
        }
        self.nodes.deinit(self.allocator);
    }

    fn deinitMaterialized(self: *StaticDataBuilder, value: MaterializedValue) void {
        self.allocator.free(value.bytes);
        deinitRelocationSlice(self.allocator, value.relocations);
        self.allocator.free(value.relocations);
    }

    fn layouts(self: *StaticDataBuilder) *const layout.Store {
        return &self.lowered.lir_result.layouts;
    }

    fn layoutValue(self: *StaticDataBuilder, layout_idx: layout.Idx) layout.Layout {
        return self.layouts().getLayout(layout_idx);
    }

    fn writeTargetWord(self: *StaticDataBuilder, bytes: []u8, offset: u32, value: u64) void {
        if (value > self.targetWordMax()) staticDataInvariant("static data word exceeds target usize");
        switch (self.word_size) {
            4 => std.mem.writeInt(u32, bytes[offset..][0..4], @intCast(value), .little),
            8 => std.mem.writeInt(u64, bytes[offset..][0..8], value, .little),
            else => unreachable, // word_size comes from TargetUsize.size(), which is 4 or 8
        }
    }

    fn writeTargetSignedWord(self: *StaticDataBuilder, bytes: []u8, offset: u32, value: i64) void {
        switch (self.word_size) {
            4 => std.mem.writeInt(i32, bytes[offset..][0..4], @intCast(value), .little),
            8 => std.mem.writeInt(i64, bytes[offset..][0..8], value, .little),
            else => unreachable, // word_size comes from TargetUsize.size(), which is 4 or 8
        }
    }

    fn targetWordMax(self: *StaticDataBuilder) u64 {
        const unused_bits: std.math.Log2Int(u64) = @intCast((8 - self.word_size) * 8);
        return @as(u64, std.math.maxInt(u64)) >> unused_bits;
    }
};

fn moduleHasProvidedData(module: *const Checked.CheckedModuleArtifact) bool {
    for (module.provided_exports.exports.items()) |provided| {
        switch (provided) {
            .data => return true,
            .procedure, .checked_error => {},
        }
    }
    return false;
}

fn hasProvidedData(modules: ModuleViews) bool {
    if (modules.root) |root| {
        if (moduleHasProvidedData(root.module)) return true;
    }
    return false;
}

fn staticDataPtrOffset(word_size: u32, element_alignment: u32, contains_refcounted: bool) u32 {
    const required_space = if (contains_refcounted) word_size * 2 else word_size;
    return alignForwardU32(required_space, element_alignment);
}

fn alignForwardU32(value: u32, alignment: u32) u32 {
    std.debug.assert(alignment != 0);
    return @intCast(std.mem.alignForward(usize, value, alignment));
}

fn staticDataInvariant(comptime message: []const u8) noreturn {
    invariant("static data invariant violated: {s}", .{message});
}

test "static data declarations are referenced" {
    std.testing.refAllDecls(@This());
}

/// Add one completed test value and return the ID allocated by its store.
fn addCompletedValueForTest(program: *lir.Program.Result, layout_idx: layout.Idx, kind: @FieldType(lir.Program.StaticDataParts, "kind"), children: []const lir.LIR.StaticDataId) Allocator.Error!lir.LIR.StaticDataId {
    const allocator = std.testing.allocator;
    const owned = try allocator.dupe(lir.LIR.StaticDataId, children);
    errdefer allocator.free(owned);
    const id: lir.LIR.StaticDataId = @fromBackingInt(@intCast(program.static_data_values.items.len));
    try program.static_data_values.append(allocator, .{
        .initializer = .none,
        .layout_idx = layout_idx,
        .parts = .{ .kind = kind, .children = owned },
    });
    return id;
}

// These inputs have no initializer procedures. Their only possible
// representation is data, including the pointers between nested values.
test "completed value parts encode shared nested lists and callables at both target widths" {
    const allocator = std.testing.allocator;
    for ([_]@import("base").target.TargetUsize{ .u32, .u64 }) |width| {
        var lowered = lir.CheckedPipeline.LoweredProgram{
            .lir_result = try lir.Program.Result.init(allocator, width),
            .main_proc = null,
            .target_usize = width,
            .runtime_value_schemas = lir.CheckedPipeline.RuntimeValueSchemaStore.init(allocator),
        };
        defer lowered.deinit();
        const program = &lowered.lir_result;
        const item_layout = try program.layouts.insertList(.opaque_ptr);
        const outer_layout = try program.layouts.insertList(item_layout);
        const callable_layout = try program.layouts.insertErasedCallable();
        const local_id = try program.store.addLocal(.{ .layout_idx = .zst });
        const ret = try program.store.addCFStmt(.{ .ret = .{ .value = local_id } }, .test_fixture);
        const proc = try program.store.addProcSpec(.{
            .identity = lir.LIR.ProcIdentity.forTest(0),
            .name = program.store.freshSyntheticSymbol(),
            .args = .empty(),
            .frame_locals = try program.store.addLocalSpan(&.{local_id}),
            .join_points = .empty(),
            .body = .some(ret),
            .ret_layout = .zst,
            .abi = .roc,
        }, .none);
        const word_id = try addCompletedValueForTest(program, .opaque_ptr, .{ .word = 7 }, &.{});
        const inner_id = try addCompletedValueForTest(program, item_layout, .{ .list = 1 }, &.{word_id});
        const outer_id = try addCompletedValueForTest(program, outer_layout, .{ .list = 2 }, &.{ inner_id, inner_id });
        const on_drop: lir.LIR.ErasedCallableOnDrop = .{ .rc_helper = .{ .op = .host_drop, .layout_idx = outer_layout } };
        const callable_id = try addCompletedValueForTest(program, callable_layout, .{ .callable = .{ .proc = proc, .on_drop = on_drop } }, &.{outer_id});
        var machine = try StaticInitializerMachine.init(allocator, &lowered, .{}, width);
        defer machine.deinit();
        const callable = try machine.evaluateStatic(callable_id);
        // Two list backings and one callable; repeated inner lists share
        // their backing instead of duplicating it.
        try std.testing.expectEqual(@as(usize, 3), machine.allocations.items.len);
        const outer = machine.static_roots[@backingInt(outer_id)].?;
        const outer_backing = machine.allocations.items[@backingInt(outer.relocations.items[0].target.allocation)].payload;
        try std.testing.expectEqual(@as(usize, 2), outer_backing.relocations.items.len);
        try std.testing.expectEqual(outer_backing.relocations.items[0].target.allocation, outer_backing.relocations.items[1].target.allocation);
        const captured = machine.allocations.items[@backingInt(callable.relocations.items[0].target.allocation)].payload;
        try std.testing.expectEqual(proc, captured.relocations.items[0].target.procedure);
        try std.testing.expectEqual(on_drop.rc_helper, captured.relocations.items[1].target.rc_helper);
        try std.testing.expectEqual(@as(u32, width.size()), captured.relocations.items[1].offset);
        try std.testing.expectEqual(layout.RcHelperKey{ .op = .incref, .layout_idx = outer_layout }, captured.relocations.items[2].target.rc_helper);
        try std.testing.expectEqual(@as(u32, 2 * width.size()), captured.relocations.items[2].offset);
        try std.testing.expectEqual(builtins.erased_callable.captureOffset(width.size()), captured.relocations.items[3].offset);
        try std.testing.expectEqual(callable, try machine.evaluateStatic(callable_id));
        try std.testing.expectEqual(@as(usize, 3), machine.allocations.items.len);
    }
}

test "completed value parts encode a field's explicit box in immutable storage" {
    const allocator = std.testing.allocator;
    for ([_]@import("base").target.TargetUsize{ .u32, .u64 }) |width| {
        var lowered = lir.CheckedPipeline.LoweredProgram{
            .lir_result = try lir.Program.Result.init(allocator, width),
            .main_proc = null,
            .target_usize = width,
            .runtime_value_schemas = lir.CheckedPipeline.RuntimeValueSchemaStore.init(allocator),
        };
        defer lowered.deinit();
        const program = &lowered.lir_result;
        const boxed_layout = try program.layouts.insertBox(.opaque_ptr);
        const record_layout = try program.layouts.putStructFields(&.{.{ .index = 0, .layout = boxed_layout }});
        const word_id = try addCompletedValueForTest(program, .opaque_ptr, .{ .word = 23 }, &.{});
        const record_id = try addCompletedValueForTest(program, record_layout, .product, &.{word_id});
        var machine = try StaticInitializerMachine.init(allocator, &lowered, .{}, width);
        defer machine.deinit();
        const value = try machine.evaluateStatic(record_id);
        try std.testing.expectEqual(@as(usize, 1), machine.allocations.items.len);
        try std.testing.expectEqual(@as(usize, 1), value.relocations.items.len);
        const backing = machine.allocations.items[@backingInt(value.relocations.items[0].target.allocation)].payload;
        try std.testing.expectEqual(@as(u8, 23), backing.bytes[0]);
        try std.testing.expectEqual(@as(usize, width.size()), backing.bytes.len);
    }
}

// A capture-free static callable is laid out for the target's word size:
// its header is four target words, so on a 32-bit target its payload is
// 16 bytes and its capture offset is 16, not the 64-bit host's 32.
test "capture-free static callable uses the target word size at both target widths" {
    const allocator = std.testing.allocator;
    for ([_]@import("base").target.TargetUsize{ .u32, .u64 }) |width| {
        var lowered = lir.CheckedPipeline.LoweredProgram{
            .lir_result = try lir.Program.Result.init(allocator, width),
            .main_proc = null,
            .target_usize = width,
            .runtime_value_schemas = lir.CheckedPipeline.RuntimeValueSchemaStore.init(allocator),
        };
        defer lowered.deinit();
        const program = &lowered.lir_result;
        const callable_layout = try program.layouts.insertErasedCallable();
        const local_id = try program.store.addLocal(.{ .layout_idx = .zst });
        const ret = try program.store.addCFStmt(.{ .ret = .{ .value = local_id } }, .test_fixture);
        const proc = try program.store.addProcSpec(.{
            .identity = lir.LIR.ProcIdentity.forTest(0),
            .name = program.store.freshSyntheticSymbol(),
            .args = .empty(),
            .frame_locals = try program.store.addLocalSpan(&.{local_id}),
            .join_points = .empty(),
            .body = .some(ret),
            .ret_layout = .zst,
            .abi = .roc,
        }, .none);
        const callable_id: lir.LIR.StaticDataId = @fromBackingInt(@intCast(program.static_data_values.items.len));
        try program.static_data_values.append(allocator, .{
            .initializer = .none,
            .layout_idx = callable_layout,
            .callable = .some(proc),
        });
        var machine = try StaticInitializerMachine.init(allocator, &lowered, .{}, width);
        defer machine.deinit();
        const callable = try machine.evaluateStatic(callable_id);
        try std.testing.expectEqual(@as(usize, 1), machine.allocations.items.len);
        const payload = machine.allocations.items[@backingInt(callable.relocations.items[0].target.allocation)].payload;
        const prefix = program.erased_capture_prefix;
        try std.testing.expectEqual(proc, payload.relocations.items[0].target.procedure);
        try std.testing.expectEqual(@as(?u32, builtins.erased_callable.captureOffset(width.size()) + prefix), payload.relocations.items[0].callable_capture_offset);
        try std.testing.expectEqual(builtins.erased_callable.payloadSizeFor(width.size(), prefix), payload.bytes.len);
    }
}
