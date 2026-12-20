//! The committed layout of a closed Boxy type (design.md "One
//! Representation Per Type"): the layout of its row-join set's
//! representative, committed through the shared layout graph so recursive
//! nominal types box their back edges exactly as every other strategy's
//! layouts do.

const std = @import("std");
const collections = @import("collections");
const layout = @import("layout");
const types = @import("types.zig");
const Common = @import("../common.zig");

/// The layout of a primitive type.
pub const primitiveLayout = Common.primitiveLayout;

const Allocator = std.mem.Allocator;
const TypeId = types.TypeId;

/// The presence slot variant of an omitted optional field.
pub const missing_label = types.missing_label;
/// The presence slot variant of a supplied optional field.
pub const present_label = types.present_label;

/// Committed layouts of closed Boxy types, memoized per joined type.
pub const Layouts = struct {
    allocator: Allocator,
    store: *types.Store,
    converter: types.Converter,
    layouts: *layout.Store,
    memo: collections.DenseMapUnmanaged(TypeId, Committed) = .empty,
    /// The recursive component of each open type `recursiveComponent` has
    /// placed, absent for one in no cycle.
    components: collections.DenseMapUnmanaged(TypeId, collections.OptionalU32) = .empty,
    /// The recursive component of each open type over size edges alone
    /// (`sizeComponent`), absent for one in no such cycle.
    size_components: collections.DenseMapUnmanaged(TypeId, collections.OptionalU32) = .empty,
    /// The members of each recursive component that a pointer slot of the
    /// component points at, by component.
    component_targets: std.ArrayList([]const TypeId) = .empty,
    /// The type variables of each recursive member asked about.
    member_vars: collections.DenseMapUnmanaged(TypeId, []const TypeId) = .empty,
    /// `onSizeCycle`'s answer for each type asked about.
    size_cycles: collections.DenseMapUnmanaged(TypeId, bool) = .empty,
    /// Whether all inline paths end before a cycle or a substitution.
    bounded_inline: collections.DenseMapUnmanaged(TypeId, bool) = .empty,

    const Committed = struct { idx: layout.Idx, digest: ?layout.GraphDigest };

    /// A component a type's descriptor composes from: one stored inline, in
    /// a struct slot (a record field or tuple element), as a tag's payload,
    /// or as a nominal's backing, or one a list or box points at.
    pub const InlineEdge = struct {
        child: TypeId,
        slot: enum { field, payload, backing, list_elem, box_payload },

        /// Whether the edge places its child inside its parent: the shared
        /// layout store's size edges, whose cycles are the components it
        /// boxes slots of. A list or box points at its child.
        pub fn placesInline(self: InlineEdge) bool {
            return switch (self.slot) {
                .field, .payload, .backing => true,
                .list_elem, .box_payload => false,
            };
        }
    };

    /// Which edges a component placement follows.
    const Edges = enum { all, size };

    pub fn deinit(self: *Layouts) void {
        self.memo.deinit(self.allocator);
        self.components.deinit(self.allocator);
        self.size_components.deinit(self.allocator);
        for (self.component_targets.items) |targets| self.allocator.free(targets);
        self.component_targets.deinit(self.allocator);
        var vars = self.member_vars.valueIterator();
        while (vars.next()) |slice| self.allocator.free(slice.*);
        self.member_vars.deinit(self.allocator);
        self.size_cycles.deinit(self.allocator);
        self.bounded_inline.deinit(self.allocator);
    }

    /// The components `ty`'s descriptor composes from: those it stores
    /// inline, as the committed layout graph has them (a tag with several
    /// payloads stores their tuple), and the one a list or box points at.
    pub fn inlineEdges(self: *Layouts, ty: TypeId, out: *std.ArrayList(InlineEdge)) Allocator.Error!void {
        switch (self.store.get(ty)) {
            .list => |elem| try out.append(self.allocator, .{ .child = elem, .slot = .list_elem }),
            .box => |payload| try out.append(self.allocator, .{ .child = payload, .slot = .box_payload }),
            .record => |record| {
                const storage = try self.recordStorage(record);
                defer self.allocator.free(storage);
                for (storage) |child| try out.append(self.allocator, .{ .child = child, .slot = .field });
            },
            .tuple => |items_span| {
                const items = try self.allocator.dupe(TypeId, self.store.span(items_span));
                defer self.allocator.free(items);
                for (items) |item| try out.append(self.allocator, .{ .child = item, .slot = .field });
            },
            .tag_union => |tag_union| {
                const tags = try self.allocator.dupe(types.Tag, self.store.tagSpan(tag_union.tags));
                defer self.allocator.free(tags);
                for (tags) |tag| {
                    const payloads = try self.allocator.dupe(TypeId, self.store.span(tag.payloads));
                    defer self.allocator.free(payloads);
                    const payload = try self.tagPayload(payloads) orelse continue;
                    try out.append(self.allocator, .{ .child = payload, .slot = .payload });
                }
            },
            .nominal => |nominal| if (nominal.has_backing) {
                try out.append(self.allocator, .{ .child = try self.converter.backing(ty), .slot = .backing });
            },
            .primitive, .empty_record, .function, .variable => {},
        }
    }

    /// The recursive component of the open type `ty` in the graph of inline
    /// components, or null when `ty` is in no cycle. Every type of a
    /// component reaches every other, so all are open when one is.
    pub fn recursiveComponent(self: *Layouts, ty: TypeId) Allocator.Error!?u32 {
        if (self.components.get(ty)) |component| return component.get();
        if (try self.converter.representationClosed(ty)) return null;
        try self.placeComponents(ty, .all);
        return self.components.get(ty).?.get();
    }

    /// The recursive component of the open type `ty` in the graph of the
    /// components it stores inline (`InlineEdge.placesInline`), or null when
    /// no such cycle holds it: the shared layout store boxes a slot only for
    /// a cycle that would otherwise place a type inside itself, so a type
    /// recursive only through a list or box has no boxed slot.
    fn sizeComponent(self: *Layouts, ty: TypeId) Allocator.Error!?u32 {
        if (self.size_components.get(ty)) |component| return component.get();
        if (try self.converter.representationClosed(ty)) return null;
        try self.placeComponents(ty, .size);
        return self.size_components.get(ty).?.get();
    }

    /// Whether the closed type `ty` stores itself inline, through its
    /// components: the cycles a committed layout breaks with recursion boxes.
    pub fn onSizeCycle(self: *Layouts, ty: TypeId) Allocator.Error!bool {
        if (self.size_cycles.get(ty)) |answer| return answer;
        const answer = try self.findSizeCycle(ty);
        try self.size_cycles.put(self.allocator, ty, answer);
        return answer;
    }

    fn findSizeCycle(self: *Layouts, ty: TypeId) Allocator.Error!bool {
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(self.allocator);
        var pending: std.ArrayList(TypeId) = .empty;
        defer pending.deinit(self.allocator);
        var edges: std.ArrayList(InlineEdge) = .empty;
        defer edges.deinit(self.allocator);
        try pending.append(self.allocator, ty);
        while (pending.pop()) |current| {
            edges.clearRetainingCapacity();
            try self.inlineEdges(current, &edges);
            for (edges.items) |edge| {
                if (!edge.placesInline()) continue;
                if (edge.child == ty) return true;
                if (!(try seen.getOrPut(self.allocator, edge.child)).found_existing) try pending.append(self.allocator, edge.child);
            }
        }
        return false;
    }

    /// Whether the type's inline size is bounded independently of all
    /// substitutions. Such a type cannot be a node on a recursive size
    /// cycle in any instantiation, even if it contains generic lists.
    pub fn alwaysInlineComponent(self: *Layouts, ty: TypeId) Allocator.Error!bool {
        if (self.inlineBound(ty)) |bound| return bound;
        const Frame = struct { ty: TypeId, end: usize };
        var frames: std.ArrayList(Frame) = .empty;
        defer frames.deinit(self.allocator);
        var edges: std.ArrayList(InlineEdge) = .empty;
        defer edges.deinit(self.allocator);
        var current = ty;
        descend: while (true) {
            const start = edges.items.len;
            // An edge back to an active frame closes a size cycle. Every
            // active ancestor then has an unbounded inline path.
            try self.bounded_inline.put(self.allocator, current, false);
            try frames.append(self.allocator, .{ .ty = current, .end = start });
            try self.inlineEdges(current, &edges);
            while (frames.getLastOrNull()) |frame| {
                while (edges.items.len > frame.end) {
                    const edge = edges.pop().?;
                    if (!edge.placesInline()) continue;
                    if (self.inlineBound(edge.child)) |bound| {
                        if (!bound) return false;
                    } else {
                        current = edge.child;
                        continue :descend;
                    }
                }
                self.bounded_inline.getPtr(frame.ty).?.* = true;
                _ = frames.pop();
            }
            return true;
        }
    }

    fn inlineBound(self: *Layouts, ty: TypeId) ?bool {
        return switch (self.store.get(ty)) {
            .primitive, .empty_record, .list, .box, .function => true,
            .variable => false,
            .record => |r| if (r.ext != .none) false else self.bounded_inline.get(ty),
            .tag_union => |u| if (u.ext != null) false else self.bounded_inline.get(ty),
            .nominal => |n| if (!n.has_backing) false else self.bounded_inline.get(ty),
            .tuple => self.bounded_inline.get(ty),
        };
    }

    /// Whether `parent` stores `edge.child` in a recursion box: a struct
    /// slot, or a tag payload that is not a struct through its nominal
    /// wrappers, leading back into `parent`'s size component, which the
    /// shared layout store boxes.
    pub fn boxedEdge(self: *Layouts, parent: TypeId, edge: InlineEdge) Allocator.Error!bool {
        const component = try self.sizeComponent(parent) orelse return false;
        if ((self.size_components.get(edge.child) orelse .none) != collections.OptionalU32.some(component)) return false;
        return switch (edge.slot) {
            .field => true,
            .payload => !try self.isProduct(edge.child),
            .backing, .list_elem, .box_payload => false,
        };
    }

    /// Whether `ty` is a record or tuple through its nominal wrappers: a
    /// product the committed layout stores inline as a tag payload, with
    /// recursion boxes in its own slots instead.
    pub fn isProduct(self: *Layouts, ty: TypeId) Allocator.Error!bool {
        var current = ty;
        while (true) switch (self.store.get(current)) {
            .record, .tuple => return true,
            .primitive, .empty_record, .tag_union, .list, .box, .function, .variable => return false,
            .nominal => |nominal| {
                if (!nominal.has_backing) return false;
                current = try self.converter.backing(current);
            },
        };
    }

    /// Whether the edge from `parent` to `edge.child` leads back into
    /// `parent`'s recursive component through a pointer: a recursion box
    /// (`boxedEdge`), or a list element or box payload, which is a pointer
    /// already.
    pub fn pointerEdge(self: *Layouts, parent: TypeId, edge: InlineEdge) Allocator.Error!bool {
        if (edge.placesInline()) return try self.boxedEdge(parent, edge);
        const component = try self.recursiveComponent(parent) orelse return false;
        return (self.components.get(edge.child) orelse .none) == collections.OptionalU32.some(component);
    }

    /// Tarjan's strongly connected components over the open types reachable
    /// from `root` through inline edges (`edges`), with an explicit stack.
    fn placeComponents(self: *Layouts, root: TypeId, comptime edges_followed: Edges) Allocator.Error!void {
        const placed = switch (edges_followed) {
            .all => &self.components,
            .size => &self.size_components,
        };
        const Frame = struct { ty: TypeId, edges: []InlineEdge, next: usize };
        var frames: std.ArrayList(Frame) = .empty;
        defer {
            for (frames.items) |frame| self.allocator.free(frame.edges);
            frames.deinit(self.allocator);
        }
        var index_of: collections.DenseMapUnmanaged(TypeId, u32) = .empty;
        defer index_of.deinit(self.allocator);
        var low: collections.DenseMapUnmanaged(TypeId, u32) = .empty;
        defer low.deinit(self.allocator);
        var on_stack: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer on_stack.deinit(self.allocator);
        var stack: std.ArrayList(TypeId) = .empty;
        defer stack.deinit(self.allocator);
        var edges: std.ArrayList(InlineEdge) = .empty;
        defer edges.deinit(self.allocator);

        var counter: u32 = 0;
        var pending_root: ?TypeId = root;
        while (pending_root != null or frames.items.len != 0) {
            if (pending_root) |ty| {
                pending_root = null;
                try index_of.put(self.allocator, ty, counter);
                try low.put(self.allocator, ty, counter);
                counter += 1;
                try stack.append(self.allocator, ty);
                try on_stack.put(self.allocator, ty, {});
                edges.clearRetainingCapacity();
                try self.inlineEdges(ty, &edges);
                if (edges_followed == .size) {
                    var kept: usize = 0;
                    for (edges.items) |edge| {
                        if (!edge.placesInline()) continue;
                        edges.items[kept] = edge;
                        kept += 1;
                    }
                    edges.shrinkRetainingCapacity(kept);
                }
                const owned = try self.allocator.dupe(InlineEdge, edges.items);
                errdefer self.allocator.free(owned);
                try frames.append(self.allocator, .{ .ty = ty, .edges = owned, .next = 0 });
                continue;
            }
            const top = &frames.items[frames.items.len - 1];
            if (top.next < top.edges.len) {
                const child = top.edges[top.next].child;
                top.next += 1;
                if (placed.contains(child)) continue;
                if (index_of.get(child)) |child_index| {
                    if (on_stack.contains(child)) {
                        const entry = low.getPtr(top.ty).?;
                        entry.* = @min(entry.*, child_index);
                    }
                    continue;
                }
                if (try self.converter.representationClosed(child)) continue;
                pending_root = child;
                continue;
            }
            const frame = frames.pop().?;
            defer self.allocator.free(frame.edges);
            const ty_low = low.get(frame.ty).?;
            if (frames.items.len != 0) {
                const parent = low.getPtr(frames.items[frames.items.len - 1].ty).?;
                parent.* = @min(parent.*, ty_low);
            }
            if (ty_low != index_of.get(frame.ty).?) continue;
            var start = stack.items.len;
            while (true) {
                start -= 1;
                if (stack.items[start] == frame.ty) break;
            }
            const members = stack.items[start..];
            var cyclic = members.len > 1;
            if (!cyclic) for (frame.edges) |edge| {
                if (edge.child == frame.ty) cyclic = true;
            };
            const component: collections.OptionalU32 = if (!cyclic) .none else switch (edges_followed) {
                .all => .some(@intCast(self.component_targets.items.len)),
                .size => .some(counter),
            };
            for (members) |member| {
                _ = on_stack.remove(member);
                try placed.put(self.allocator, member, component);
            }
            if (edges_followed == .all and cyclic) try self.component_targets.append(self.allocator, try self.pointerTargets(members));
            stack.shrinkRetainingCapacity(start);
        }
    }

    fn pointerTargets(self: *Layouts, members: []const TypeId) Allocator.Error![]const TypeId {
        var targets: std.ArrayList(TypeId) = .empty;
        errdefer targets.deinit(self.allocator);
        var seen: collections.DenseMapUnmanaged(TypeId, void) = .empty;
        defer seen.deinit(self.allocator);
        var edges: std.ArrayList(InlineEdge) = .empty;
        defer edges.deinit(self.allocator);
        for (members) |member| {
            edges.clearRetainingCapacity();
            try self.inlineEdges(member, &edges);
            for (edges.items) |edge| {
                if (!try self.pointerEdge(member, edge)) continue;
                if ((try seen.getOrPut(self.allocator, edge.child)).found_existing) continue;
                try targets.append(self.allocator, edge.child);
            }
        }
        return try targets.toOwnedSlice(self.allocator);
    }

    /// The presence-slot type `[#Missing, #Present(payload)]` of an
    /// optional field (design.md "Field Kinds").
    pub fn presenceSlot(self: *Layouts, payload: TypeId) Allocator.Error!TypeId {
        return try self.store.intern(.{ .tag_union = .{ .tags = &.{
            .{ .name = try self.store.internName(missing_label), .payloads = &.{} },
            .{ .name = try self.store.internName(present_label), .payloads = &.{payload} },
        }, .ext = null } });
    }

    /// The payload of `ty` when it is an optional field's presence slot.
    pub fn presenceSlotPayload(self: *const Layouts, ty: TypeId) ?TypeId {
        return self.store.presenceSlotPayload(ty);
    }

    /// The stored type of a record field: its value type for an inline slot,
    /// its presence slot otherwise.
    pub fn fieldStorage(self: *Layouts, field: types.Field) Allocator.Error!TypeId {
        return switch (field.kind) {
            .inline_slot => field.ty,
            .presence_slot => try self.presenceSlot(field.ty),
            .variable_slot => try self.store.variable(field.slot_variable),
        };
    }

    /// The stored types of `record`'s slots, by storage index: its fields,
    /// then its unnamed fields. Caller frees.
    pub fn recordStorage(self: *Layouts, record: types.Record) Allocator.Error![]TypeId {
        const fields = self.store.fieldSpan(record.fields);
        const padding = self.store.paddingTypes(record);
        const storage = try self.allocator.alloc(TypeId, fields.len + padding.len);
        errdefer self.allocator.free(storage);
        for (fields, storage[0..fields.len]) |field, *slot| slot.* = try self.fieldStorage(field);
        @memcpy(storage[fields.len..], padding);
        return storage;
    }

    /// The payload type a tag variant stores: nothing, its one argument, or a
    /// tuple of its arguments.
    pub fn tagPayload(self: *Layouts, payloads: []const TypeId) Allocator.Error!?TypeId {
        return switch (payloads.len) {
            0 => null,
            1 => payloads[0],
            else => try self.store.intern(.{ .tuple = payloads }),
        };
    }

    /// Whether a component of type `ty` stored at `slot` is held in a box
    /// the committed layout inserted to break a recursive type. A `Box` the
    /// type states itself, including through nominal wrappers, is the
    /// component's own representation.
    pub fn isRecursionBox(self: *Layouts, slot: layout.Idx, ty: TypeId) Allocator.Error!bool {
        if (self.layouts.getLayout(slot).tag != .box) return false;
        var current = ty;
        while (self.store.get(current) == .nominal) current = try self.converter.backing(current);
        return self.store.get(current) != .box;
    }

    /// The committed layout of the closed type `ty`.
    pub fn layoutOf(self: *Layouts, ty: TypeId) Allocator.Error!layout.Idx {
        if (std.debug.runtime_safety) {
            if (!try self.converter.representationClosed(ty)) types.invariant("asked for the committed layout of an open type");
        }
        if (self.memo.get(ty)) |committed| return committed.idx;
        if (try self.directLayout(ty)) |idx| {
            try self.memo.put(self.allocator, ty, .{ .idx = idx, .digest = null });
            return idx;
        }
        return self.commitLayout(.value, ty);
    }

    /// Generic hosted externs have the declared container layout, but an open
    /// box is opaque to the host. Only closed Roc types enter the value-layout cache.
    pub fn hostAbiLayout(self: *Layouts, ty: TypeId) Allocator.Error!layout.Idx {
        if (try self.converter.representationClosed(ty)) return self.layoutOf(ty);
        if (self.store.get(ty) == .box) return self.layouts.insertBox(.opaque_ptr);
        return self.commitLayout(.host, ty);
    }

    const LayoutUse = enum { value, host };

    fn commitLayout(self: *Layouts, comptime use: LayoutUse, ty: TypeId) Allocator.Error!layout.Idx {
        var graph = layout.Graph{};
        defer graph.deinit(self.allocator);
        var nodes: collections.DenseMapUnmanaged(TypeId, layout.GraphNodeId) = .empty;
        defer nodes.deinit(self.allocator);
        var order: std.ArrayList(TypeId) = .empty;
        defer order.deinit(self.allocator);

        // Reserve one node per reachable type that needs one; fill every
        // node once all are reserved, so back edges resolve to their node.
        const root = try self.input(use, &graph, &nodes, &order, ty);
        var cursor: usize = 0;
        while (cursor < order.items.len) : (cursor += 1) {
            const node_ty = order.items[cursor];
            const node = nodes.get(node_ty).?;
            const content = try self.nodeContent(use, &graph, &nodes, &order, node_ty);
            graph.setNode(node, content);
        }

        var commit = try self.layouts.commitGraph(&graph, root);
        defer commit.deinit(self.allocator);
        if (layout.graphInputCommitted(root)) |idx| return idx;
        if (use == .host) return commit.value_layouts[@backingInt(layout.graphInputLocal(root).?)];
        var it = nodes.iterator();
        while (it.next()) |entry| {
            const index = @backingInt(entry.value_ptr.*);
            const digest: ?layout.GraphDigest = if (commit.digests.len > index) commit.digests[index] else null;
            const new_idx = commit.value_layouts[index];
            try self.memo.put(self.allocator, entry.key_ptr.*, .{ .idx = new_idx, .digest = digest });
        }
        return self.memo.get(ty).?.idx;
    }

    /// A layout that needs no graph node.
    fn directLayout(self: *Layouts, ty: TypeId) Allocator.Error!?layout.Idx {
        return switch (self.store.get(ty)) {
            .primitive => |primitive| primitiveLayout(primitive),
            .empty_record => .zst,
            .function => try self.layouts.insertErasedCallable(),
            // `Box(function)` is the function's erased callable, which is
            // already an allocation of its own (design.md "Host ABI").
            .box => |payload| if (self.store.isErasedBoxPayload(payload)) try self.layouts.insertErasedCallable() else null,
            .variable => types.invariant("a type variable reached committed layout selection"),
            .record, .tuple, .tag_union, .list, .nominal => null,
        };
    }

    fn input(self: *Layouts, comptime use: LayoutUse, graph: *layout.Graph, nodes: *collections.DenseMapUnmanaged(TypeId, layout.GraphNodeId), order: *std.ArrayList(TypeId), ty: TypeId) Allocator.Error!layout.GraphInput {
        if (nodes.get(ty)) |node| return layout.localGraphInput(node);
        if (self.memo.get(ty)) |committed| {
            if (committed.digest) |digest| {
                const node = try graph.addCommitted(self.allocator, committed.idx, digest);
                try nodes.put(self.allocator, ty, node);
                return layout.localGraphInput(node);
            }
            return layout.committedGraphInput(committed.idx);
        }
        if (use == .host and self.store.get(ty) == .box and !try self.converter.representationClosed(ty)) {
            return layout.committedGraphInput(try self.layouts.insertBox(.opaque_ptr));
        }
        if (try self.directLayout(ty)) |idx| return layout.committedGraphInput(idx);
        const node = try graph.reserveNode(self.allocator);
        try nodes.put(self.allocator, ty, node);
        try order.append(self.allocator, ty);
        return layout.localGraphInput(node);
    }

    fn nodeContent(self: *Layouts, comptime use: LayoutUse, graph: *layout.Graph, nodes: *collections.DenseMapUnmanaged(TypeId, layout.GraphNodeId), order: *std.ArrayList(TypeId), ty: TypeId) Allocator.Error!layout.GraphNode {
        switch (self.store.get(ty)) {
            .list => |elem| return .{ .list = try self.input(use, graph, nodes, order, elem) },
            .box => |payload| return .{ .box = try self.input(use, graph, nodes, order, payload) },
            .tuple => |items_span| {
                const items = try self.allocator.dupe(TypeId, self.store.span(items_span));
                defer self.allocator.free(items);
                const fields = try self.allocator.alloc(layout.GraphField, items.len);
                defer self.allocator.free(fields);
                for (items, fields, 0..) |item, *field, index| {
                    field.* = .{ .index = @intCast(index), .child = try self.input(use, graph, nodes, order, item) };
                }
                return .{ .struct_ = try graph.appendFields(self.allocator, fields) };
            },
            .record => |record| {
                if (record.ext != .none) types.invariant("an open record reached committed layout selection");
                const storage = try self.recordStorage(record);
                defer self.allocator.free(storage);
                const fields = try self.allocator.alloc(layout.GraphField, storage.len);
                defer self.allocator.free(fields);
                if (record.declared.get()) |declared| {
                    for (self.store.declaredSlots(declared), fields) |slot, *field| {
                        field.* = .{ .index = slot, .child = try self.input(use, graph, nodes, order, storage[slot]), .is_padding = slot >= record.fields.len };
                    }
                    return .{ .struct_ = graph.declaredOrder(try graph.appendFields(self.allocator, fields)) };
                }
                for (storage, fields, 0..) |slot_ty, *field, index| {
                    field.* = .{ .index = @intCast(index), .child = try self.input(use, graph, nodes, order, slot_ty) };
                }
                return .{ .struct_ = try graph.appendFields(self.allocator, fields) };
            },
            .tag_union => |tag_union| {
                if (tag_union.ext != null) types.invariant("an open tag union reached committed layout selection");
                const tags = try self.allocator.dupe(types.Tag, self.store.tagSpan(tag_union.tags));
                defer self.allocator.free(tags);
                const refs = try self.allocator.alloc(layout.GraphInput, tags.len);
                defer self.allocator.free(refs);
                for (tags, refs) |tag, *ref| {
                    const payloads = try self.allocator.dupe(TypeId, self.store.span(tag.payloads));
                    defer self.allocator.free(payloads);
                    ref.* = if (try self.tagPayload(payloads)) |payload|
                        try self.input(use, graph, nodes, order, payload)
                    else
                        layout.committedGraphInput(.zst);
                }
                return .{ .tag_union = try graph.appendRefs(self.allocator, refs) };
            },
            .nominal => |nominal| {
                if (!nominal.has_backing) types.invariant("an opaque type without a backing reached committed layout selection");
                const backing = try self.converter.backing(ty);
                return .{ .nominal = try self.input(use, graph, nodes, order, backing) };
            },
            .primitive, .empty_record, .function, .variable => unreachable, // `directLayout` answers these
        }
    }
};
