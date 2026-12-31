//! Stores Layout values by index.

const std = @import("std");
const builtin = @import("builtin");
const TypeDigestHasher = @import("base").TypeDigestHasher;
const recursive_digest = @import("base").recursive_digest;
const Allocator = std.mem.Allocator;
const tracy = @import("tracy");
const base = @import("base");
const collections = @import("collections");
const builtins = @import("builtins");

const layout_mod = @import("layout.zig");
const graph_mod = @import("./graph.zig");
const rc_helper = @import("./rc_helper.zig");
const layout_shape = @import("layout_shape");
const field_order = layout_shape.field_order;
const CaptureSlots = @import("./capture_slots.zig").CaptureSlots;
const digest_mod = @import("./digest.zig");

const target = base.target;
/// A strongly connected component of one layout graph commit.
const LayoutComponentId = enum(u32) { _ };
const LayoutComponentColumn = collections.OptionalIndexColumn(LayoutComponentId);
const BoxNodeColumn = collections.OptionalIndexColumn(GraphNodeId);
const Layout = layout_mod.Layout;
const LayoutTag = layout_mod.LayoutTag;
const Idx = layout_mod.Idx;
const StructField = layout_mod.StructField;
const Scalar = layout_mod.Scalar;
const StructData = layout_mod.StructData;
const StructIdx = layout_mod.StructIdx;
const TagUnionVariant = layout_mod.TagUnionVariant;
const TagUnionData = layout_mod.TagUnionData;
const TagUnionIdx = layout_mod.TagUnionIdx;
const SizeAlign = layout_mod.SizeAlign;
const ListInfo = layout_mod.ListInfo;
const BoxInfo = layout_mod.BoxInfo;
const StructInfo = layout_mod.StructInfo;
const TagUnionInfo = layout_mod.TagUnionInfo;
const LayoutGraph = graph_mod.Graph;
const GraphNodeId = graph_mod.NodeId;
const GraphRef = graph_mod.Ref;

/// Debug-only counts of the work this store's walks do, read by the scaling
/// tests that pin their growth.
pub const work_counts = struct {
    /// Layout pairs `Store.acceptsAtHoles` compares.
    pub var accepts_at_holes_pairs: u64 = 0;
    /// Struct fields read while numbering ownership slots.
    pub var ownership_slot_field_reads: u64 = 0;
    /// Children a graph commit checks while resolving nodes on a cycle's path.
    pub var commit_graph_child_checks: u64 = 0;
};

fn countWork(counter: *u64) void {
    if (builtin.mode == .debug) counter.* += 1;
}

/// The local nodes a graph node refers to, in field and variant order.
const GraphChildren = struct {
    graph: *const LayoutGraph,
    node: graph_mod.Node,
    index: usize = 0,

    fn init(graph: *const LayoutGraph, node: graph_mod.Node) GraphChildren {
        return .{ .graph = graph, .node = node };
    }

    fn next(self: *GraphChildren) ?GraphNodeId {
        while (true) {
            const ref: GraphRef = switch (self.node) {
                .pending, .committed, .erased_callable => return null,
                .nominal, .box, .list, .closure => |child| blk: {
                    if (self.index != 0) return null;
                    break :blk child;
                },
                .struct_ => |span| blk: {
                    const fields = self.graph.getFields(span);
                    if (self.index >= fields.len) return null;
                    break :blk fields[self.index].child;
                },
                .tag_union => |span| blk: {
                    const refs = self.graph.getRefs(span);
                    if (self.index >= refs.len) return null;
                    break :blk refs[self.index];
                },
            };
            self.index += 1;
            switch (ref) {
                .canonical => {},
                .local => |child| return child,
            }
        }
    }
};

/// The position the next row of a table gets, as the field type `Position`
/// that names it. A table that has already filled every position reports
/// allocation failure rather than narrowing past the field.
fn nextRowPosition(comptime Position: type, len: u64) std.mem.Allocator.Error!Position {
    return std.math.cast(Position, len) orelse error.OutOfMemory;
}

/// Errors that can occur during layout computation
/// Stores Layout instances by Idx.
///
/// This is a GLOBAL layout store that serves all modules in the build.
/// Layout indices are only meaningful within their originating store, so using
/// per-module stores causes crashes when layout indices cross module boundaries.
pub const Store = struct {
    const Self = @This();

    /// Facts about one layout that depend on everything it reaches, settled
    /// when the layout is finished so every later query is one read.
    pub const LayoutFacts = packed struct(u8) {
        /// The layout lies on a cycle of the layout graph: a value of it can
        /// hold, at some depth, another value of the same layout. Every such
        /// cycle passes through a list or a box, and those are the layouts
        /// whose teardown is queued (see `rc_helper.Plan`).
        on_cycle: bool = false,
        /// See `layoutHoldsHole`.
        holds_hole: bool = false,
        unused: u6 = 0,
    };

    pub const BuiltinListAbi = struct {
        elem_layout_idx: ?Idx,
        elem_layout: Layout,
        elem_size: u32,
        elem_alignment: u32,
        contains_refcounted: bool,
    };

    pub const BuiltinBoxAbi = struct {
        elem_layout_idx: ?Idx,
        elem_layout: Layout,
        elem_size: u32,
        elem_alignment: u32,
        contains_refcounted: bool,
    };

    /// Allocator for all internal allocations
    allocator: std.mem.Allocator,

    layouts: collections.SafeList(Layout),
    /// The list layout each layout resolves to through boxes, if any.
    resolved_list_layouts: collections.SafeList(collections.OptionalId(Idx)),
    /// What each layout's position in the layout graph decides about it.
    layout_facts: collections.SafeList(LayoutFacts),
    tuple_elems: collections.SafeList(Idx),
    struct_fields: StructField.SafeMultiList,
    /// Each committed struct field's byte offset for both pointer widths,
    /// parallel to `struct_fields`.
    struct_field_offsets: collections.SafeList(layout_mod.WidthValues(u32)),
    /// For each committed struct, its fields' positions ordered by original
    /// index, parallel to `struct_fields` over the struct's field range.
    struct_field_original_order: collections.SafeList(u32),
    /// Each committed struct field's first ownership slot (see
    /// `ownershipSlotCount`), parallel to `struct_fields`.
    struct_field_ownership_slots: collections.SafeList(u32),
    struct_data: collections.SafeList(StructData),
    tag_union_variants: TagUnionVariant.SafeMultiList,
    tag_union_data: collections.SafeList(TagUnionData),

    // Structural interning cache for non-scalar layouts. Keys are canonical
    // binary encodings of layout shape.
    interned_layouts: InternedLayouts,
    /// Every interned layout's key bytes, one after another; the intern map
    /// holds each key as a span of this buffer.
    interned_key_bytes: std.ArrayList(u8),
    scratch_intern_key: std.ArrayList(u8),
    /// Field offsets for both pointer widths of the struct most recently
    /// measured by `measureStructFields`, in its field order.
    scratch_field_offsets: std.ArrayList(layout_mod.WidthValues(u32)) = .empty,

    // Recursive layout graphs need a representation-complete key because their
    // ordinary layout keys necessarily contain provisional cycle indices.
    // These keys identify a node by its position in its reduced recursive
    // group (see `RecursiveGraphAnalysis`), so nodes describing the same
    // infinite logical graph share a layout. Graphs that differ only in
    // their recursion boxes meet at `recursive_commit_layouts`.
    /// The recursive-graph key of every node committed as part of a
    /// recursive graph, with the layout it committed to, in commit order.
    /// Keys identify logical graphs, not layouts: graphs that differ only in
    /// whether a recursion box is explicit or inserted by the commit have
    /// different keys and the same layout, so one layout can have several
    /// keys. Only commits read them, so a viewed store has none.
    recursive_layout_keys: collections.SafeList(RecursiveLayoutKey),
    /// Position in `recursive_layout_keys` of each key, looked up by key.
    interned_recursive_graphs: RecursiveGraphIndex,
    /// Every layout a commit with recursive nodes created, by content digest,
    /// so a later such commit reuses the layout for the same representation
    /// rather than building a second one (see `commitWorkingGraph`).
    recursive_commit_layouts: std.AutoHashMapUnmanaged(digest_mod.Digest, Idx),
    // Every recursive group settled by a commit, so a graph committed later
    // that unrolls one (possibly against `committed` leaves) or ties a copy
    // whose references lead back into one resolves to that group's keys.
    recursive_digests: recursive_digest.Settled,

    // The target's usize type (32-bit or 64-bit) - used for layout calculations
    // This is critical for cross-compilation (e.g., compiling for wasm32 on a 64-bit host)
    target_usize: target.TargetUsize,

    /// Memoized content digests, shared by every reader of this store.
    digest_cache: *digest_mod.DigestCache,
    /// Scratch memory of `commitGraph`, reset after each commit with its
    /// capacity kept for the next one.
    commit_scratch: collections.SingleThreadArena.State = .{},

    // Number of sentinel layouts that are pre-populated in the layout store.
    // Must be kept in sync with the sentinel values in layout.zig Idx enum.
    const num_primitives = 25;

    /// Get the sentinel Idx for a given scalar type using pure arithmetic - no branches!
    /// This relies on the careful ordering of ScalarTag and Idx enum values.
    pub fn idxFromScalar(scalar: Scalar) Idx {
        return switch (scalar.tag) {
            .str => .str,
            .int => @fromBackingInt(@intCast(2 + @backingInt(scalar.getInt()))),
            .frac => @fromBackingInt(@intCast(@as(u32, 12) + (@backingInt(scalar.getFrac()) - @backingInt(@TypeOf(scalar.getFrac()).f32)))),
            .opaque_ptr => .opaque_ptr,
            .vector => @fromBackingInt(@intCast(@as(u32, 17) + @backingInt(scalar.getVector()))),
        };
    }

    pub fn init(
        allocator: std.mem.Allocator,
        target_usize: target.TargetUsize,
    ) std.mem.Allocator.Error!Self {
        var self = Self{
            .allocator = allocator,
            .layouts = .{},
            .resolved_list_layouts = .{},
            .layout_facts = .{},
            .tuple_elems = .{},
            .struct_fields = .{},
            .struct_field_offsets = .{},
            .struct_field_original_order = .{},
            .struct_field_ownership_slots = .{},
            .struct_data = .{},
            .tag_union_variants = .{},
            .tag_union_data = .{},
            .interned_layouts = .empty,
            .interned_key_bytes = .empty,
            .scratch_intern_key = .empty,
            .recursive_layout_keys = .{},
            .interned_recursive_graphs = .empty,
            .recursive_commit_layouts = .empty,
            .recursive_digests = recursive_digest.Settled.init(allocator, recursive_digest_domain),
            .target_usize = target_usize,
            .digest_cache = try digest_mod.DigestCache.create(allocator),
        };
        errdefer self.deinit();
        self.tag_union_variants = try TagUnionVariant.SafeMultiList.initCapacity(allocator, 64);
        self.tag_union_data = try collections.SafeList(TagUnionData).initCapacity(allocator, 64);
        const layouts = &self.layouts;
        const tag_union_variants = &self.tag_union_variants;
        const tag_union_data = &self.tag_union_data;

        // Reserve canonical tag-union metadata index 0 for the shared two-nullary enum
        // representation. `layout.Idx.bool` is just a stable handle to this ordinary
        // tag-union layout so control-flow code can reference it conveniently.
        {
            const expected_idx = tag_union_variants.len();
            const idx = try tag_union_variants.append(allocator, .{ .payload_layout = .zst });
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = tag_union_variants.len();
            const idx = try tag_union_variants.append(allocator, .{ .payload_layout = .zst });
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = tag_union_data.items().len;
            const idx = try tag_union_data.append(allocator, .{
                .size = layout_mod.WidthValues(u32).both(1, 1),
                .discriminant_offset = layout_mod.WidthValues(u32).both(0, 0),
                .discriminant_size = 1,
                .variants = .{
                    .start = 0,
                    .count = 2,
                },
                // Both variants are zero-sized (no payload), so this builtin
                // two-nullary enum contains no refcounted data.
                .contains_refcounted = false,
            });
            std.debug.assert(@backingInt(idx) == expected_idx);
        }

        // Pre-populate primitive type layouts in order matching the Idx enum.
        // Changing the order of these can break things!
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.boolType());
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.str());
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.u8));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.i8));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.u16));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.i16));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.u32));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.i32));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.u64));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.i64));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.u128));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.int(.i128));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.frac(.f32));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.frac(.f64));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.frac(.dec));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.opaquePtr());
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.zst());
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        inline for (std.enums.values(layout_mod.Vector)) |vector| {
            const expected_idx = layouts.items().len;
            const idx = try layouts.append(allocator, Layout.vector(vector));
            std.debug.assert(@backingInt(idx) == expected_idx);
        }

        std.debug.assert(layouts.len() == num_primitives);

        self.tuple_elems = try collections.SafeList(Idx).initCapacity(allocator, 512);
        self.struct_fields = try StructField.SafeMultiList.initCapacity(allocator, 512);
        self.struct_field_offsets = try collections.SafeList(layout_mod.WidthValues(u32)).initCapacity(allocator, 512);
        self.struct_field_original_order = try collections.SafeList(u32).initCapacity(allocator, 512);
        self.struct_field_ownership_slots = try collections.SafeList(u32).initCapacity(allocator, 512);
        self.struct_data = try collections.SafeList(StructData).initCapacity(allocator, 512);

        try self.buildExistingLayoutInternKey(Layout.boolType());
        try self.rememberScratchInternKey(.bool);
        try self.resolved_list_layouts.ensureTotalCapacity(allocator, num_primitives);
        try self.layout_facts.ensureTotalCapacity(allocator, num_primitives);
        for (0..num_primitives) |_| {
            _ = self.resolved_list_layouts.appendAssumeCapacity(.none);
            _ = self.layout_facts.appendAssumeCapacity(.{});
        }
        return self;
    }

    pub const GraphCommit = struct {
        root_idx: Idx,
        value_layouts: []Idx,
        /// Recursive-graph digest per input node, resolved through nominals.
        /// Null for a node that resolves to a bare canonical ref. Producers
        /// record these with the committed layout so a later graph can reuse
        /// the layout as a `committed` leaf (see `LayoutGraph.addCommitted`).
        digests: []?graph_mod.Digest = &.{},

        pub fn deinit(self_commit: *GraphCommit, allocator: std.mem.Allocator) void {
            allocator.free(self_commit.value_layouts);
            allocator.free(self_commit.digests);
        }
    };

    pub fn deinit(self: *Self) void {
        self.resolved_list_layouts.deinit(self.allocator);
        self.layout_facts.deinit(self.allocator);
        self.layouts.deinit(self.allocator);
        self.tuple_elems.deinit(self.allocator);
        self.struct_fields.deinit(self.allocator);
        self.struct_field_offsets.deinit(self.allocator);
        self.struct_field_original_order.deinit(self.allocator);
        self.struct_field_ownership_slots.deinit(self.allocator);
        self.struct_data.deinit(self.allocator);
        self.tag_union_variants.deinit(self.allocator);
        self.tag_union_data.deinit(self.allocator);
        self.interned_layouts.deinit(self.allocator);
        self.interned_key_bytes.deinit(self.allocator);
        self.scratch_intern_key.deinit(self.allocator);
        self.scratch_field_offsets.deinit(self.allocator);
        self.recursive_layout_keys.deinit(self.allocator);
        self.interned_recursive_graphs.deinit(self.allocator);
        self.recursive_commit_layouts.deinit(self.allocator);
        self.recursive_digests.deinit();
        self.digest_cache.destroy(self.allocator);
        self.commit_scratch.promote(self.allocator).deinit();
    }

    /// Content digest of a committed layout; see `digest.zig`.
    pub fn contentDigest(self: *const Self, idx: Idx) std.mem.Allocator.Error!digest_mod.Digest {
        return try self.digest_cache.get(self, idx);
    }

    fn appendInternKeyValue(self: *Self, value: anytype) std.mem.Allocator.Error!void {
        var copy = value;
        try self.scratch_intern_key.appendSlice(self.allocator, std.mem.asBytes(&copy));
    }

    fn appendInternKeyIdx(self: *Self, layout_idx: Idx) std.mem.Allocator.Error!void {
        const raw_layout: u32 = @intCast(@backingInt(layout_idx));
        try self.appendInternKeyValue(raw_layout);
    }

    fn startInternKey(self: *Self, tag: LayoutTag) std.mem.Allocator.Error!void {
        self.scratch_intern_key.clearRetainingCapacity();
        const raw_tag: u8 = @intCast(@backingInt(tag));
        try self.appendInternKeyValue(raw_tag);
    }

    /// An interned layout key: a span of `interned_key_bytes`.
    pub const InternKey = struct { start: u32, len: u32 };

    /// Interned layouts by key, hashed and compared by their key bytes.
    pub const InternedLayouts = std.HashMapUnmanaged(InternKey, Idx, InternKeyContext, std.hash_map.default_max_load_percentage);

    /// Hashes and compares stored keys by the bytes they span.
    pub const InternKeyContext = struct {
        bytes: []const u8,

        pub fn hash(ctx: InternKeyContext, key: InternKey) u64 {
            return std.hash.Wyhash.hash(0, ctx.bytes[key.start..][0..key.len]);
        }

        pub fn eql(ctx: InternKeyContext, a: InternKey, b: InternKey) bool {
            return keyBytesEqual(ctx.bytes[a.start..][0..a.len], ctx.bytes[b.start..][0..b.len]);
        }
    };

    /// Looks a stored key up by bytes not yet stored.
    const InternKeyAdapter = struct {
        bytes: []const u8,

        pub fn hash(_: InternKeyAdapter, key: []const u8) u64 {
            return std.hash.Wyhash.hash(0, key);
        }

        pub fn eql(ctx: InternKeyAdapter, key: []const u8, stored: InternKey) bool {
            return keyBytesEqual(key, ctx.bytes[stored.start..][0..stored.len]);
        }
    };

    /// Intern keys are encoded layout fields, compared byte for byte.
    fn keyBytesEqual(a: []const u8, b: []const u8) bool {
        if (a.len != b.len) return false;
        for (a, b) |left, right| if (left != right) return false;
        return true;
    }

    fn internKeyContext(self: *const Self) InternKeyContext {
        return .{ .bytes = self.interned_key_bytes.items };
    }

    fn internedLayout(self: *const Self, key: []const u8) ?Idx {
        return self.interned_layouts.getAdapted(key, InternKeyAdapter{ .bytes = self.interned_key_bytes.items });
    }

    fn lookupInternedScratchKey(self: *Self) ?Idx {
        return self.internedLayout(self.scratch_intern_key.items);
    }

    fn rememberScratchInternKey(self: *Self, idx: Idx) std.mem.Allocator.Error!void {
        const start = self.interned_key_bytes.items.len;
        try self.interned_key_bytes.appendSlice(self.allocator, self.scratch_intern_key.items);
        errdefer self.interned_key_bytes.shrinkRetainingCapacity(start);
        const key = InternKey{ .start = @intCast(start), .len = @intCast(self.scratch_intern_key.items.len) };
        try self.interned_layouts.putContext(self.allocator, key, idx, self.internKeyContext());
    }

    fn publishExistingLayoutInternKey(self: *Self, idx: Idx) std.mem.Allocator.Error!void {
        try self.buildExistingLayoutInternKey(self.getLayout(idx));
        if (self.interned_layouts.getPtrAdapted(@as([]const u8, self.scratch_intern_key.items), InternKeyAdapter{ .bytes = self.interned_key_bytes.items })) |existing| {
            existing.* = idx;
            return;
        }
        try self.rememberScratchInternKey(idx);
    }

    fn buildStructInternKeyFromFields(
        self: *Self,
        sort_key: layout_mod.SortKey,
        fields: []const StructField,
    ) std.mem.Allocator.Error!void {
        // Size is derived from (sort_key, fields), so it is not part of the key.
        try self.startInternKey(.struct_);
        try self.appendInternKeyValue(@as(u8, @backingInt(sort_key)));
        try self.appendInternKeyValue(@as(u32, @intCast(fields.len)));
        for (fields) |field| {
            try self.appendInternKeyValue(field.index);
            try self.appendInternKeyIdx(field.layout);
            try self.appendInternKeyValue(@as(u8, @intFromBool(field.is_padding)));
        }
    }

    fn buildTagUnionInternKeyFromVariants(
        self: *Self,
        sort_key: layout_mod.SortKey,
        discriminant_size: u8,
        variant_layouts: []const Idx,
    ) std.mem.Allocator.Error!void {
        // Size and discriminant offset are derived, so only the discriminant size
        // (plus sort key and variants) participates in the key.
        try self.startInternKey(.tag_union);
        try self.appendInternKeyValue(@as(u8, @backingInt(sort_key)));
        try self.appendInternKeyValue(discriminant_size);
        try self.appendInternKeyValue(@as(u32, @intCast(variant_layouts.len)));
        for (variant_layouts) |payload_layout| {
            try self.appendInternKeyIdx(payload_layout);
        }
    }

    fn buildExistingLayoutInternKey(self: *Self, layout: Layout) std.mem.Allocator.Error!void {
        switch (layout.tag) {
            .scalar => base.invariant("layout.Store invariant violated: scalar layouts have fixed indices and no intern key", .{}),
            .zst => try self.startInternKey(.zst),
            .hole => try self.startInternKey(.hole),
            .dynamic => try self.startInternKey(.dynamic),
            .box => {
                try self.startInternKey(.box);
                try self.appendInternKeyIdx(layout.getIdx());
            },
            .ptr => {
                try self.startInternKey(.ptr);
                try self.appendInternKeyIdx(layout.getIdx());
            },
            .box_of_zst => try self.startInternKey(.box_of_zst),
            .erased_callable => try self.startInternKey(.erased_callable),
            .list => {
                try self.startInternKey(.list);
                try self.appendInternKeyIdx(layout.getIdx());
            },
            .list_of_zst => try self.startInternKey(.list_of_zst),
            .closure => {
                try self.startInternKey(.closure);
                try self.appendInternKeyIdx(layout.getClosure().captures_layout_idx);
            },
            .struct_ => {
                const info = self.getStructInfo(layout);
                try self.startInternKey(.struct_);
                try self.appendInternKeyValue(@as(u8, @backingInt(layout.getStruct().sort_key)));
                try self.appendInternKeyValue(@as(u32, @intCast(info.fields.len)));
                for (0..info.fields.len) |i| {
                    const field = info.fields.get(i);
                    try self.appendInternKeyValue(field.index);
                    try self.appendInternKeyIdx(field.layout);
                    try self.appendInternKeyValue(@as(u8, @intFromBool(field.is_padding)));
                }
            },
            .tag_union => {
                const info = self.getTagUnionInfo(layout);
                try self.startInternKey(.tag_union);
                try self.appendInternKeyValue(@as(u8, @backingInt(layout.getTagUnion().sort_key)));
                try self.appendInternKeyValue(info.data.discriminant_size);
                try self.appendInternKeyValue(@as(u32, @intCast(info.variants.len)));
                for (0..info.variants.len) |i| {
                    const variant = info.variants.get(i);
                    try self.appendInternKeyIdx(variant.payload_layout);
                }
            },
        }
    }

    pub fn reserveLayout(self: *Self, layout: Layout) std.mem.Allocator.Error!Idx {
        // Every layout index must fit `Idx`.
        const idx: Idx = @fromBackingInt(std.math.cast(@typeInfo(Idx).@"enum".tag_type, self.layouts.len()) orelse return error.OutOfMemory);
        const safe_list_idx = try self.layouts.append(self.allocator, layout);
        std.debug.assert(@backingInt(safe_list_idx) == @backingInt(idx));
        _ = try self.resolved_list_layouts.append(self.allocator, .of(self.computeResolvedListLayoutIdx(idx)));
        // A layout reserved outside a graph commit names only finished
        // layouts, so it closes no cycle. A graph commit settles the facts of
        // the layouts it reserved once they are finished.
        _ = try self.layout_facts.append(self.allocator, .{ .holds_hole = self.reachesHole(idx) });
        return idx;
    }

    /// Intern the struct of `fields`, which `measureStructFields` measured last.
    fn internStructShape(
        self: *Self,
        metrics: StructMetrics,
        fields: []const StructField,
    ) std.mem.Allocator.Error!Idx {
        const sort_key = metrics.sort_key;
        try self.buildStructInternKeyFromFields(sort_key, fields);
        if (self.lookupInternedScratchKey()) |existing| return existing;

        const fields_start = self.struct_fields.len();
        for (fields) |field| {
            const expected_idx = self.struct_fields.len();
            const idx = try self.struct_fields.append(self.allocator, field);
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        try self.appendStructFieldPlacement(fields);

        const contains_refcounted = self.computeStructContainsRefcounted(fields);
        const slots = self.computeStructOwnershipSlots(fields, contains_refcounted);
        const struct_idx = StructIdx{ .int_idx = try nextRowPosition(@FieldType(StructIdx, "int_idx"), self.struct_data.len()) };
        const expected_idx = self.struct_data.items().len;
        const struct_data_idx = try self.struct_data.append(self.allocator, .{
            .size = metrics.sizes,
            .fields = .{
                .start = @intCast(fields_start),
                .count = @intCast(fields.len),
            },
            .contains_refcounted = contains_refcounted,
            .expands_fields = slots.expands_fields,
            .ownership_slots = slots.count,
        });
        std.debug.assert(@backingInt(struct_data_idx) == expected_idx);

        const layout_idx = try self.reserveLayout(Layout.struct_(sort_key, struct_idx));
        try self.rememberScratchInternKey(layout_idx);
        return layout_idx;
    }

    fn internTagUnionShape(
        self: *Self,
        sizes: layout_mod.WidthValues(u32),
        discriminant_offsets: layout_mod.WidthValues(u32),
        discriminant_size: u8,
        variant_layouts: []const Idx,
    ) std.mem.Allocator.Error!Idx {
        if (variant_layouts.len > layout_mod.max_tag_union_variants) return error.OutOfMemory;
        const sort_key = self.tagUnionVariantsSortKey(variant_layouts, discriminant_size);
        try self.buildTagUnionInternKeyFromVariants(
            sort_key,
            discriminant_size,
            variant_layouts,
        );
        if (self.lookupInternedScratchKey()) |existing| return existing;

        const variants_start: u32 = @intCast(self.tag_union_variants.len());
        for (variant_layouts) |variant_layout_idx| {
            const expected_idx = self.tag_union_variants.len();
            const idx = try self.tag_union_variants.append(self.allocator, .{
                .payload_layout = variant_layout_idx,
            });
            std.debug.assert(@backingInt(idx) == expected_idx);
        }

        const contains_refcounted = self.computeTagUnionContainsRefcounted(variant_layouts);
        const tag_union_data_idx: u32 = try nextRowPosition(@FieldType(TagUnionIdx, "int_idx"), self.tag_union_data.len());
        {
            const expected_idx = self.tag_union_data.items().len;
            const idx = try self.tag_union_data.append(self.allocator, .{
                .size = sizes,
                .discriminant_offset = discriminant_offsets,
                .discriminant_size = discriminant_size,
                .variants = .{
                    .start = variants_start,
                    .count = @intCast(variant_layouts.len),
                },
                .contains_refcounted = contains_refcounted,
            });
            std.debug.assert(@backingInt(idx) == expected_idx);
        }

        const layout_idx = try self.reserveLayout(Layout.tagUnion(sort_key, .{ .int_idx = @intCast(tag_union_data_idx) }));
        try self.rememberScratchInternKey(layout_idx);
        return layout_idx;
    }

    /// Insert a Box layout with the given element layout.
    ///
    /// Note: A Box of a zero-sized type doesn't need to (and can't) be inserted,
    /// because it's already considered a scalar. To get one of those, call Idx.fromScalar()
    /// passing the .box_of_zst scalar.
    pub fn insertBox(self: *Self, elem_idx: Idx) std.mem.Allocator.Error!Idx {
        const layout = Layout.box(elem_idx);
        return try self.insertLayout(layout);
    }

    /// Insert a compiler-internal pointer layout with the given element layout.
    /// `ptr` layouts are never refcounted; they are introduced by the TRMC pass
    /// for hole/head locals and must never appear as struct fields, tag payloads,
    /// or list elements.
    pub fn insertPtr(self: *Self, elem_idx: Idx) std.mem.Allocator.Error!Idx {
        const layout = Layout.ptr(elem_idx);
        return try self.insertLayout(layout);
    }

    /// Look up a serially prepared pointer layout without touching shared scratch.
    pub fn getPtr(self: *const Self, elem_idx: Idx) ?Idx {
        var key: [1 + @sizeOf(u32)]u8 = undefined;
        key[0] = @intCast(@backingInt(LayoutTag.ptr));
        const raw_idx: u32 = @intCast(@backingInt(elem_idx));
        @memcpy(key[1..], std.mem.asBytes(&raw_idx));
        return self.internedLayout(&key);
    }

    test "getPtr reads prepared layouts without changing intern scratch" {
        var store = try Self.init(std.testing.allocator, target.TargetUsize.native);
        defer store.deinit();
        try std.testing.expect(store.getPtr(.u64) == null);
        const ptr = try store.insertPtr(.u64);
        _ = try store.insertBox(.u8);
        const scratch = try std.testing.allocator.dupe(u8, store.scratch_intern_key.items);
        defer std.testing.allocator.free(scratch);
        const count = store.layoutCount();
        const frozen: *const Self = &store;
        try std.testing.expectEqual(ptr, frozen.getPtr(.u64).?);
        try std.testing.expect(frozen.getPtr(.u8) == null);
        try std.testing.expectEqual(count, store.layoutCount());
        try std.testing.expectEqualSlices(u8, scratch, store.scratch_intern_key.items);
    }

    /// Insert the canonical runtime layout for an erased callable behind a
    /// `Box(function)` boundary. The value is one pointer to a Roc refcounted
    /// allocation whose payload stores the callable header followed by inline
    /// capture bytes.
    pub fn insertErasedCallable(self: *Self) std.mem.Allocator.Error!Idx {
        return try self.insertLayout(Layout.erasedCallable());
    }

    /// Insert a List layout with the given element layout.
    ///
    /// Note: A List of a zero-sized type doesn't need to (and can't) be inserted,
    /// because it's already considered a scalar. To get one of those, call Idx.fromScalar()
    /// passing the .list_of_zst scalar.
    pub fn insertList(self: *Self, elem_idx: Idx) std.mem.Allocator.Error!Idx {
        const layout = Layout.list(elem_idx);
        return try self.insertLayout(layout);
    }

    /// Insert a record layout from field layouts in canonical record-field order.
    /// The shared layout commit sorts by descending sort key, then canonical
    /// semantic index.
    pub fn putRecord(self: *Self, field_layouts: []const Layout) std.mem.Allocator.Error!Idx {
        return self.putTuple(field_layouts);
    }

    /// Insert a struct layout from semantic fields.
    /// `fields[i].index` is the canonical semantic field index used to break
    /// ties between equal sort keys.
    pub fn putStructFields(self: *Self, fields: []const StructField) std.mem.Allocator.Error!Idx {
        const trace = tracy.traceNamed(@src(), "layoutStore.putStructFields");
        defer trace.end();

        if (fields.len == 0) {
            return self.ensureZstLayout();
        }

        // Most records have a handful of fields; those stay on the stack.
        var temp_buffer: [16 * @sizeOf(StructField)]u8 align(@alignOf(StructField)) = undefined;
        var temp_storage = std.heap.BufferFirstAllocator.init(&temp_buffer, self.allocator);
        const temp_allocator = temp_storage.allocator();
        var temp_fields = std.ArrayList(StructField).empty;
        defer temp_fields.deinit(temp_allocator);
        try temp_fields.appendSlice(temp_allocator, fields);
        try self.sortStructFields(temp_fields.items);

        const metrics = try self.measureStructFields(temp_fields.items);
        if (metrics.sizes.get(.u64) == 0) {
            return try self.ensureZstLayout();
        }
        return self.internStructShape(metrics, temp_fields.items);
    }

    /// Insert a nominal record struct layout from semantic fields given in
    /// DECLARED order. Unlike `putStructFields`, which sorts structural records and
    /// tuples by sort key, this keeps the declared order verbatim and inserts
    /// C-style padding between fields as alignment requires. Used only for nominal
    /// records that opt into declared-order layout with an unnamed `_` field; the
    /// slice order is the source declaration order.
    pub fn putNominalStructFields(self: *Self, fields: []const StructField) std.mem.Allocator.Error!Idx {
        if (fields.len == 0) {
            return self.ensureZstLayout();
        }

        const metrics = try self.measureStructFields(fields);
        if (metrics.sizes.get(.u64) == 0) {
            return try self.ensureZstLayout();
        }
        return self.internStructShape(metrics, fields);
    }

    /// Describe a capture's owned fields after a non-owning runtime prefix.
    /// Static callable callbacks must skip the same prefix as their entrypoint.
    pub fn putPrefixedCaptureLayout(self: *Self, capture: Idx, prefix_size: u32) std.mem.Allocator.Error!Idx {
        if (prefix_size == 0) return capture;
        var fields = std.ArrayList(StructField).empty;
        defer fields.deinit(self.allocator);
        var remaining = prefix_size;
        while (remaining != 0) {
            const width: u32 = if (remaining >= 16) 16 else 1;
            try fields.append(self.allocator, .{
                .index = @intCast(fields.items.len),
                .layout = if (width == 16) .u128 else .u8,
                .is_padding = true,
            });
            remaining -= width;
        }
        try fields.append(self.allocator, .{ .index = @intCast(fields.items.len), .layout = capture });
        return self.putNominalStructFields(fields.items);
    }

    /// Insert a tuple layout from concrete element layouts. The shared layout
    /// commit sorts by descending sort key, then original tuple index.
    pub fn putTuple(self: *Self, element_layouts: []const Layout) std.mem.Allocator.Error!Idx {
        // Most records have a handful of fields; those stay on the stack.
        var temp_buffer: [16 * @sizeOf(StructField)]u8 align(@alignOf(StructField)) = undefined;
        var temp_storage = std.heap.BufferFirstAllocator.init(&temp_buffer, self.allocator);
        const temp_allocator = temp_storage.allocator();
        var temp_fields = std.ArrayList(StructField).empty;
        defer temp_fields.deinit(temp_allocator);

        for (element_layouts, 0..) |elem_layout, i| {
            const elem_idx = try self.insertLayout(elem_layout);
            try temp_fields.append(temp_allocator, .{ .index = @intCast(i), .layout = elem_idx });
        }

        return self.putStructFields(temp_fields.items);
    }

    /// Sort structural-record / tuple fields by the total canonical key:
    /// descending target-independent sort key, then ascending semantic index.
    /// This is independent of the order in which callers present the fields.
    fn sortStructFields(self: *Self, fields: []StructField) std.mem.Allocator.Error!void {
        if (fields.len <= 1) return;

        // Each field's key reads its layout once, not once per comparison.
        const Keyed = struct { key: field_order.StructuralField, field: StructField };
        var keyed_buffer: [16 * @sizeOf(Keyed)]u8 align(@alignOf(Keyed)) = undefined;
        var keyed_storage = std.heap.BufferFirstAllocator.init(&keyed_buffer, self.allocator);
        const keyed_allocator = keyed_storage.allocator();
        const keyed = try keyed_allocator.alloc(Keyed, fields.len);
        defer keyed_allocator.free(keyed);
        for (fields, keyed) |field, *entry| entry.* = .{
            .key = .{
                .sort_key = if (field.is_padding) .align_1 else self.getLayout(field.layout).sortKey(),
                .semantic_index = field.index,
            },
            .field = field,
        };
        std.sort.pdq(Keyed, keyed, {}, struct {
            fn lessThan(_: void, a: Keyed, b: Keyed) bool {
                return field_order.comesBefore(a.key, b.key);
            }
        }.lessThan);
        for (keyed, fields) |entry, *field| field.* = entry.field;
    }

    /// Create a tag union layout from pre-computed variant payload layouts.
    /// `variant_layouts[i]` is the layout Idx for variant i's payload
    /// (use ensureZstLayout() for no-payload variants).
    /// Tags must be sorted alphabetically; variant_layouts[i] corresponds
    /// to the tag at sorted index i.
    pub fn putTagUnion(self: *Self, variant_layouts: []const Idx) std.mem.Allocator.Error!Idx {
        // Single-variant tag unions keep their tag_union layout but use an implicit
        // discriminant, so they do not reserve any discriminant bytes in memory.
        const discriminant_size: u8 = TagUnionData.discriminantSize(variant_layouts.len);

        // Size and discriminant offset, precomputed for both pointer widths.
        const m32 = self.tagUnionMetricsAt(variant_layouts, discriminant_size, .u32);
        const m64 = self.tagUnionMetricsAt(variant_layouts, discriminant_size, .u64);
        if (m64.size == 0) {
            return try self.ensureZstLayout();
        }

        return self.internTagUnionShape(
            layout_mod.WidthValues(u32).both(m32.size, m64.size),
            layout_mod.WidthValues(u32).both(m32.discriminant_offset, m64.discriminant_offset),
            discriminant_size,
            variant_layouts,
        );
    }

    fn buildUninternedStructLayout(
        self: *Self,
        input_fields: []const StructField,
        order: graph_mod.FieldSpan.FieldOrder,
    ) std.mem.Allocator.Error!Layout {
        std.debug.assert(input_fields.len >= 1);

        // Most records have a handful of fields; those stay on the stack.
        var temp_buffer: [16 * @sizeOf(StructField)]u8 align(@alignOf(StructField)) = undefined;
        var temp_storage = std.heap.BufferFirstAllocator.init(&temp_buffer, self.allocator);
        const temp_allocator = temp_storage.allocator();
        var temp_fields = std.ArrayList(StructField).empty;
        defer temp_fields.deinit(temp_allocator);
        try temp_fields.appendSlice(temp_allocator, input_fields);
        if (order == .structural) try self.sortStructFields(temp_fields.items);

        const metrics = try self.measureStructFields(temp_fields.items);
        if (metrics.sizes.get(.u64) == 0) {
            return Layout.zst();
        }

        const fields_start = self.struct_fields.len();
        for (temp_fields.items) |field| {
            const expected_idx = self.struct_fields.len();
            const idx = try self.struct_fields.append(self.allocator, field);
            std.debug.assert(@backingInt(idx) == expected_idx);
        }
        try self.appendStructFieldPlacement(temp_fields.items);

        const contains_refcounted = self.computeStructContainsRefcounted(temp_fields.items);
        const slots = self.computeStructOwnershipSlots(temp_fields.items, contains_refcounted);
        const struct_idx = StructIdx{ .int_idx = try nextRowPosition(@FieldType(StructIdx, "int_idx"), self.struct_data.len()) };
        const expected_idx = self.struct_data.items().len;
        const struct_data_idx = try self.struct_data.append(self.allocator, .{
            .size = metrics.sizes,
            .fields = .{
                .start = @intCast(fields_start),
                .count = @intCast(temp_fields.items.len),
            },
            .contains_refcounted = contains_refcounted,
            .expands_fields = slots.expands_fields,
            .ownership_slots = slots.count,
        });
        std.debug.assert(@backingInt(struct_data_idx) == expected_idx);

        return Layout.struct_(metrics.sort_key, struct_idx);
    }

    fn buildUninternedTagUnionLayout(self: *Self, variant_layouts: []const Idx) std.mem.Allocator.Error!Layout {
        std.debug.assert(variant_layouts.len >= 1);
        if (variant_layouts.len > layout_mod.max_tag_union_variants) return error.OutOfMemory;

        const discriminant_size: u8 = TagUnionData.discriminantSize(variant_layouts.len);
        const m32 = self.tagUnionMetricsAt(variant_layouts, discriminant_size, .u32);
        const m64 = self.tagUnionMetricsAt(variant_layouts, discriminant_size, .u64);
        if (m64.size == 0) {
            return Layout.zst();
        }
        const sizes = layout_mod.WidthValues(u32).both(m32.size, m64.size);
        const discriminant_offsets = layout_mod.WidthValues(u32).both(m32.discriminant_offset, m64.discriminant_offset);

        const variants_start: u32 = @intCast(self.tag_union_variants.len());
        for (variant_layouts) |variant_layout_idx| {
            const expected_idx = self.tag_union_variants.len();
            const idx = try self.tag_union_variants.append(self.allocator, .{
                .payload_layout = variant_layout_idx,
            });
            std.debug.assert(@backingInt(idx) == expected_idx);
        }

        const contains_refcounted = self.computeTagUnionContainsRefcounted(variant_layouts);
        const tag_union_data_idx: u32 = try nextRowPosition(@FieldType(TagUnionIdx, "int_idx"), self.tag_union_data.len());
        {
            const expected_idx = self.tag_union_data.items().len;
            const idx = try self.tag_union_data.append(self.allocator, .{
                .size = sizes,
                .discriminant_offset = discriminant_offsets,
                .discriminant_size = discriminant_size,
                .variants = .{
                    .start = variants_start,
                    .count = @intCast(variant_layouts.len),
                },
                .contains_refcounted = contains_refcounted,
            });
            std.debug.assert(@backingInt(idx) == expected_idx);
        }

        return Layout.tagUnion(self.tagUnionVariantsSortKey(variant_layouts, discriminant_size), .{ .int_idx = @intCast(tag_union_data_idx) });
    }

    /// One recursive-graph key and the layout it committed to.
    pub const RecursiveLayoutKey = struct {
        key: RecursiveGraphAnalysis.RecursiveKey,
        layout: Idx,
    };
    /// Positions in `recursive_layout_keys`, hashed and compared by the key
    /// stored there.
    pub const RecursiveGraphIndex = std.HashMapUnmanaged(u32, void, RecursiveKeyContext, std.hash_map.default_max_load_percentage);

    /// Recursive-graph keys are SHA-256 digests, so their leading bytes are
    /// already a uniform hash.
    fn recursiveKeyHash(key: *const RecursiveGraphAnalysis.RecursiveKey) u64 {
        return std.mem.readInt(u64, key[0..8], .little);
    }

    pub const RecursiveKeyContext = struct {
        entries: []const RecursiveLayoutKey,

        pub fn hash(ctx: RecursiveKeyContext, position: u32) u64 {
            return recursiveKeyHash(&ctx.entries[position].key);
        }

        pub fn eql(_: RecursiveKeyContext, a: u32, b: u32) bool {
            // Each key is stored at exactly one position.
            return a == b;
        }
    };

    /// Looks a stored position up by its key.
    const RecursiveKeyAdapter = struct {
        entries: []const RecursiveLayoutKey,

        pub fn hash(_: RecursiveKeyAdapter, key: RecursiveGraphAnalysis.RecursiveKey) u64 {
            return recursiveKeyHash(&key);
        }

        pub fn eql(ctx: RecursiveKeyAdapter, key: RecursiveGraphAnalysis.RecursiveKey, position: u32) bool {
            return std.meta.eql(key, ctx.entries[position].key);
        }
    };

    /// The committed layout of a recursive-graph key, if any.
    fn recursiveGraphLayout(self: *const Self, key: RecursiveGraphAnalysis.RecursiveKey) ?Idx {
        const entries = self.recursive_layout_keys.items();
        const position = self.interned_recursive_graphs.getKeyAdapted(key, RecursiveKeyAdapter{ .entries = entries }) orelse return null;
        return entries[position].layout;
    }

    /// Record the layout a new recursive-graph key committed to.
    fn recordRecursiveLayoutKey(self: *Self, key: RecursiveGraphAnalysis.RecursiveKey, layout_idx: Idx) std.mem.Allocator.Error!void {
        const position: u32 = @intCast(self.recursive_layout_keys.len());
        try self.interned_recursive_graphs.ensureUnusedCapacityContext(self.allocator, 1, .{ .entries = self.recursive_layout_keys.items() });
        _ = try self.recursive_layout_keys.append(self.allocator, .{ .key = key, .layout = layout_idx });
        self.interned_recursive_graphs.putAssumeCapacityNoClobberContext(position, {}, .{ .entries = self.recursive_layout_keys.items() });
    }

    /// Every recursive-graph key with its layout, in commit order.
    pub fn recursiveLayoutKeys(self: *const Self) []const RecursiveLayoutKey {
        return self.recursive_layout_keys.items();
    }
    /// Digest domain of recursive layout keys.
    pub const recursive_digest_domain = "roc.layout.recursive-graph.v3";

    /// Canonical identity of every recursive node of a temporary layout
    /// graph.
    ///
    /// Every non-nominal node of the graph is reduced by the shared
    /// recursive-type reduction (`base.recursive_digest`) against the store's
    /// settled recursive groups. Nominal nodes are transparent: references
    /// resolve through them and they carry no identity of their own. A
    /// `committed` leaf carries the digest its node settled to when it was
    /// committed, so it digests exactly like a re-expansion of that
    /// subgraph, and a reference to a canonical layout is that layout's
    /// index.
    const RecursiveGraphAnalysis = struct {
        /// Identity per recursive node or its unrolled copy; null otherwise.
        keys: []?RecursiveKey,
        /// Settled digest per node resolved through nominals; null when the
        /// node resolves to a bare canonical ref.
        digests: []?RecursiveKey,

        pub const RecursiveKey = graph_mod.Digest;

        /// Analyze `graph` with temporaries and results in `scratch`; the
        /// store's `settled` groups grow in their own allocator.
        fn init(
            scratch: Allocator,
            graph: *const LayoutGraph,
            settled: *recursive_digest.Settled,
        ) Allocator.Error!RecursiveGraphAnalysis {
            const node_count = graph.nodes.items.len;
            const keys = try scratch.alloc(?RecursiveKey, node_count);
            @memset(keys, null);
            const node_digests = try scratch.alloc(?RecursiveKey, node_count);

            // The reduction node of every node that is neither nominal nor
            // committed; absent for those.
            const reduction_node = try scratch.alloc(collections.OptionalU32, node_count);
            var reduction = recursive_digest.Graph.init(scratch);
            for (graph.nodes.items, reduction_node) |node, *index| {
                index.* = switch (node) {
                    .nominal, .committed => .none,
                    .pending, .box, .list, .closure, .erased_callable, .struct_, .tag_union => .some(try reduction.addNode()),
                };
            }
            for (reduction_node, 0..) |optional_index, i| {
                const index = optional_index.get() orelse continue;
                reduction.beginNode(index);
                var hasher = TypeDigestHasher.init();
                try encodeNode(graph, @intCast(i), ContentSink{
                    .graph = graph,
                    .reduction = &reduction,
                    .reduction_node = reduction_node,
                    .hasher = &hasher,
                });
                reduction.endNode(index, hasher.finalResult());
            }
            try reduction.resolve(settled, null);

            for (reduction_node, keys) |optional_index, *key| {
                const index = optional_index.get() orelse continue;
                switch (reduction.resolution(index)) {
                    .acyclic => {},
                    .folded, .cyclic => key.* = reduction.digest(index),
                }
            }
            for (node_digests, 0..) |*digest, i| {
                digest.* = switch (resolveNominalRef(graph, .{ .local = @fromBackingInt(@intCast(i)) })) {
                    .canonical => null,
                    .local => |node_id| switch (graph.getNode(node_id)) {
                        .committed => |committed| graph.committedDigest(committed),
                        .pending, .nominal, .box, .list, .closure, .erased_callable, .struct_, .tag_union => reduction.digest(reduction_node[@backingInt(node_id)].get().?),
                    },
                };
            }

            return .{
                .keys = keys,
                .digests = node_digests,
            };
        }

        fn resolveNominalRef(graph: *const LayoutGraph, start: GraphRef) GraphRef {
            var current = start;
            var remaining = graph.nodes.items.len + 1;
            while (remaining > 0) : (remaining -= 1) {
                switch (current) {
                    .canonical => return current,
                    .local => |node_id| switch (graph.getNode(node_id)) {
                        .nominal => |child| current = child,
                        .pending, .committed, .box, .list, .closure, .erased_callable, .struct_, .tag_union => return current,
                    },
                }
            }
            base.invariant("layout.Store invariant violated: logical layout graph contained a nominal-only cycle", .{});
        }

        /// The single encoding of one non-nominal node: a content-kind
        /// discriminator, every non-reference value, and its ordered child
        /// references resolved through nominals via `sink.child`.
        fn encodeNode(graph: *const LayoutGraph, node_index: u32, sink: anytype) Allocator.Error!void {
            switch (graph.getNode(@fromBackingInt(@intCast(node_index)))) {
                .nominal, .committed => unreachable, // the analysis resolves children through nominals and settles committed leaves without encoding them
                .pending => base.invariant("layout.Store invariant violated: commitGraph received a reserved node that was never filled", .{}),
                .box => |child| {
                    try sink.writeByte(0);
                    try sink.child(resolveNominalRef(graph, child));
                },
                .list => |child| {
                    try sink.writeByte(1);
                    try sink.child(resolveNominalRef(graph, child));
                },
                .closure => |child| {
                    try sink.writeByte(2);
                    try sink.child(resolveNominalRef(graph, child));
                },
                .erased_callable => try sink.writeByte(3),
                .struct_ => |span| {
                    try sink.writeByte(4);
                    try sink.writeByte(@backingInt(span.order));
                    const fields = graph.getFields(span);
                    try sink.writeU32(@intCast(fields.len));
                    for (fields) |field| {
                        try sink.writeU32(field.index);
                        try sink.writeByte(@as(u8, @intFromBool(field.is_padding)) | @as(u8, @intFromBool(field.captures_function)) << 1);
                        try sink.child(resolveNominalRef(graph, field.child));
                    }
                },
                .tag_union => |span| {
                    try sink.writeByte(5);
                    const refs = graph.getRefs(span);
                    try sink.writeU32(@intCast(refs.len));
                    for (refs) |child| {
                        try sink.child(resolveNominalRef(graph, child));
                    }
                },
            }
        }

        /// Hashes a node's encoding with every child as a bare slot and
        /// hands its ordered children to the reduction.
        const ContentSink = struct {
            graph: *const LayoutGraph,
            reduction: *recursive_digest.Graph,
            reduction_node: []const collections.OptionalU32,
            hasher: *TypeDigestHasher,

            fn writeByte(self_sink: ContentSink, value: u8) Allocator.Error!void {
                self_sink.hasher.update(&.{value});
            }

            fn writeU32(self_sink: ContentSink, value: u32) Allocator.Error!void {
                recursive_digest.writeU32(self_sink.hasher, value);
            }

            fn child(self_sink: ContentSink, ref: GraphRef) Allocator.Error!void {
                self_sink.hasher.update(&.{0xff});
                try self_sink.reduction.putChild(switch (ref) {
                    .canonical => |layout_idx| .{ .settled = canonicalIdentity(layout_idx) },
                    .local => |node_id| switch (self_sink.graph.getNode(node_id)) {
                        .committed => |committed| .{ .settled = self_sink.graph.committedDigest(committed) },
                        .nominal => unreachable, // children resolve through nominals before reaching the sink
                        .pending, .box, .list, .closure, .erased_callable, .struct_, .tag_union => .{ .node = self_sink.reduction_node[@backingInt(node_id)].get().? },
                    },
                });
            }
        };

        /// The identity a reference to an already canonical layout
        /// contributes: the layout itself.
        fn canonicalIdentity(layout_idx: Idx) RecursiveKey {
            var hasher = TypeDigestHasher.init();
            recursive_digest.writeBytes(&hasher, recursive_digest_domain);
            recursive_digest.writeBytes(&hasher, "canonical");
            recursive_digest.writeU32(&hasher, @backingInt(layout_idx));
            return hasher.finalResult();
        }
    };

    fn translateGraphRef(mapping: []const GraphRef, ref: GraphRef) GraphRef {
        return switch (ref) {
            .canonical => ref,
            .local => |node_id| mapping[@backingInt(node_id)],
        };
    }

    /// The layout of `field`'s slot, given the layout its value or its
    /// recursion box has.
    fn fieldSlotLayout(self: *Self, capture_slots: *CaptureSlots, field: graph_mod.Field, child: Idx) Allocator.Error!Idx {
        if (!field.captures_function or !try capture_slots.boxes(self, child)) return child;
        return try self.insertBox(child);
    }

    /// Whether a slot edge between two nodes of one size cycle is boxed. A
    /// struct's slot edge is boxed. A tag union's payload edge is boxed unless
    /// the payload resolves through nominal wrappers to a struct, which stays
    /// inline with its own slot edges in the cycle boxed. A nominal has its
    /// backing's layout, so spelling a type as a nominal node over its backing
    /// or as the backing alone never changes which slots are boxed.
    fn boxesRecursiveSlotEdge(graph: *const LayoutGraph, parent_id: GraphNodeId, child_id: GraphNodeId) bool {
        return switch (graph.getNode(parent_id)) {
            .struct_ => true,
            .tag_union => switch (RecursiveGraphAnalysis.resolveNominalRef(graph, .{ .local = child_id })) {
                .canonical => base.invariant("layout.Store invariant violated: a size cycle's payload resolved to a canonical layout", .{}),
                .local => |resolved_id| switch (graph.getNode(resolved_id)) {
                    .struct_ => false,
                    .pending, .committed, .nominal, .box, .list, .closure, .erased_callable, .tag_union => true,
                },
            },
            .pending, .committed, .nominal, .box, .list, .closure, .erased_callable => false,
        };
    }

    /// Canonically intern a whole temporary logical layout graph.
    /// This is the one shared commit point where recursive nominal size cycles
    /// become explicit box layouts for final executable `LIR` consumption.
    pub fn commitGraph(self: *Self, graph: *const LayoutGraph, root: GraphRef) Allocator.Error!GraphCommit {
        switch (root) {
            .canonical => |layout_idx| return .{
                .root_idx = layout_idx,
                .value_layouts = &.{},
            },
            .local => {},
        }

        var scratch_arena = self.commit_scratch.promote(self.allocator);
        defer {
            _ = scratch_arena.reset(.retain_capacity);
            self.commit_scratch = scratch_arena.state;
        }
        const scratch = scratch_arena.allocator();

        const analysis = try RecursiveGraphAnalysis.init(scratch, graph, &self.recursive_digests);

        const node_count = graph.nodes.items.len;
        const mapping = try scratch.alloc(GraphRef, node_count);
        var working = LayoutGraph{};
        try working.nodes.ensureTotalCapacity(scratch, node_count);
        try working.fields.ensureTotalCapacity(scratch, graph.fields.items.len);
        try working.refs.ensureTotalCapacity(scratch, graph.refs.items.len);
        var pending_recursive = std.AutoHashMap(RecursiveGraphAnalysis.RecursiveKey, GraphRef).init(scratch);
        var has_recursive_node = false;

        for (graph.nodes.items, 0..) |node, i| {
            switch (node) {
                .committed => |committed| {
                    mapping[i] = .{ .canonical = committed.idx };
                    continue;
                },
                .pending, .nominal, .box, .list, .closure, .erased_callable, .struct_, .tag_union => {},
            }
            if (analysis.keys[i]) |key| {
                if (self.recursiveGraphLayout(key)) |layout_idx| {
                    mapping[i] = .{ .canonical = layout_idx };
                    continue;
                }
                if (pending_recursive.get(key)) |existing| {
                    mapping[i] = existing;
                    continue;
                }
            }

            const node_id = try working.reserveNode(scratch);
            const local: GraphRef = .{ .local = node_id };
            mapping[i] = local;
            if (analysis.keys[i]) |key| {
                try pending_recursive.put(key, local);
                has_recursive_node = true;
            }
        }

        try translateGraphNodes(scratch, graph, mapping, &working);

        const value_layouts = try self.allocator.alloc(Idx, node_count);
        errdefer self.allocator.free(value_layouts);

        const working_layouts: []const Idx = if (working.nodes.items.len != 0)
            try self.commitWorkingGraph(scratch, &working, has_recursive_node)
        else
            &.{};

        for (mapping, value_layouts) |mapped, *value_layout| {
            value_layout.* = switch (mapped) {
                .canonical => |layout_idx| layout_idx,
                .local => |node_id| working_layouts[@backingInt(node_id)],
            };
        }

        for (analysis.keys, 0..) |maybe_key, i| {
            const key = maybe_key orelse continue;
            if (self.recursiveGraphLayout(key)) |existing| {
                std.debug.assert(existing == value_layouts[i]);
            } else {
                try self.recordRecursiveLayoutKey(key, value_layouts[i]);
            }
        }

        const root_idx = switch (translateGraphRef(mapping, root)) {
            .canonical => |layout_idx| layout_idx,
            .local => |node_id| working_layouts[@backingInt(node_id)],
        };
        return .{
            .root_idx = root_idx,
            .value_layouts = value_layouts,
            .digests = try self.allocator.dupe(?graph_mod.Digest, analysis.digests),
        };
    }

    /// Fill every reserved node of `destination` from the `source` nodes
    /// `mapping` sends to it, with children translated through `mapping`. Several
    /// source nodes may map to one target node; the first fills it. Callers
    /// map `committed` source nodes to canonical refs.
    fn translateGraphNodes(
        scratch: Allocator,
        source: *const LayoutGraph,
        mapping: []const GraphRef,
        destination: *LayoutGraph,
    ) Allocator.Error!void {
        const initialized = try scratch.alloc(bool, destination.nodes.items.len);
        @memset(initialized, false);
        var fields = std.ArrayList(graph_mod.Field).empty;
        var refs = std.ArrayList(GraphRef).empty;

        for (source.nodes.items, 0..) |node, i| {
            const destination_node_id = switch (mapping[i]) {
                .canonical => continue,
                .local => |node_id| node_id,
            };
            const destination_index = @backingInt(destination_node_id);
            if (initialized[destination_index]) continue;
            initialized[destination_index] = true;

            const translated_node: graph_mod.Node = switch (node) {
                .committed => unreachable, // callers map committed nodes to canonical refs
                .pending => base.invariant("layout.Store invariant violated: commitGraph received a reserved node that was never filled", .{}),
                .nominal => |child| .{ .nominal = translateGraphRef(mapping, child) },
                .box => |child| .{ .box = translateGraphRef(mapping, child) },
                .list => |child| .{ .list = translateGraphRef(mapping, child) },
                .closure => |child| .{ .closure = translateGraphRef(mapping, child) },
                .erased_callable => .erased_callable,
                .struct_ => |span| blk: {
                    fields.clearRetainingCapacity();
                    try fields.ensureTotalCapacity(scratch, span.len);
                    for (source.getFields(span)) |field| {
                        fields.appendAssumeCapacity(.{
                            .index = field.index,
                            .child = translateGraphRef(mapping, field.child),
                            .is_padding = field.is_padding,
                            .captures_function = field.captures_function,
                        });
                    }
                    var translated = try destination.appendFields(scratch, fields.items);
                    if (span.order == .declared) translated = destination.declaredOrder(translated);
                    break :blk .{ .struct_ = translated };
                },
                .tag_union => |span| blk: {
                    refs.clearRetainingCapacity();
                    try refs.ensureTotalCapacity(scratch, span.len);
                    for (source.getRefs(span)) |child| {
                        refs.appendAssumeCapacity(translateGraphRef(mapping, child));
                    }
                    break :blk .{ .tag_union = try destination.appendRefs(scratch, refs.items) };
                },
            };
            destination.setNode(destination_node_id, translated_node);
        }
    }

    /// The explicit `.box` node over `ref`'s target, seen through nominal
    /// wrappers, if the commit's graph has one.
    fn explicitBoxNode(
        graph: *const LayoutGraph,
        box_node_of_target: BoxNodeColumn.View,
        ref: GraphRef,
    ) ?GraphNodeId {
        return switch (RecursiveGraphAnalysis.resolveNominalRef(graph, ref)) {
            .canonical => null,
            .local => |target_id| box_node_of_target.get(@backingInt(target_id)),
        };
    }

    /// Commit a working graph, returning each node's value layout.
    ///
    /// Distinct logical graphs can describe one layout: a graph whose
    /// recursion box is explicit and one whose box the commit inserts have
    /// different recursive-graph keys and the same runtime representation.
    /// Structural interning gives such acyclic layouts one index, but a
    /// cyclic layout is built in raw slots of its own, so a commit with
    /// recursive nodes checks the content digest of every layout it created
    /// against those of earlier recursive commits and against each other.
    /// A node whose layout duplicates another is redirected to that layout
    /// (or to the node that made it) and the graph is committed again
    /// without the duplicates, so every representation keeps one layout
    /// index, which is what lets equal content digests stand for equal
    /// layouts. The layouts of the first attempt that the second does not
    /// reuse stay in the store unreferenced. The recursion boxes a commit
    /// inserts are not nodes, so the redirect cannot reach them; a commit
    /// instead gives a recursive slot an explicit `.box` node over the same
    /// target when the graph has one (`explicitBoxNode`).
    fn commitWorkingGraph(
        self: *Self,
        scratch: Allocator,
        working: *const LayoutGraph,
        has_recursive_node: bool,
    ) Allocator.Error![]const Idx {
        const layouts_before = self.layouts.len();
        const first = try self.commitGraphUncached(scratch, working);
        if (!has_recursive_node) return first;

        const node_count = working.nodes.items.len;
        const redirect = try scratch.alloc(?GraphRef, node_count);
        @memset(redirect, null);
        var has_duplicate = false;
        var created = std.AutoHashMap(digest_mod.Digest, u32).init(scratch);
        for (first, 0..) |layout_idx, i| {
            if (@backingInt(layout_idx) < layouts_before) continue;
            const digest = try self.contentDigest(layout_idx);
            if (self.recursive_commit_layouts.get(digest)) |existing| {
                redirect[i] = .{ .canonical = existing };
                has_duplicate = true;
                continue;
            }
            const entry = try created.getOrPut(digest);
            if (!entry.found_existing) {
                entry.value_ptr.* = @intCast(i);
            } else if (first[entry.value_ptr.*] != layout_idx) {
                redirect[i] = .{ .local = @fromBackingInt(entry.value_ptr.*) };
                has_duplicate = true;
            }
        }

        const committed = if (!has_duplicate) first else blk: {
            // A redirect target is a layout an earlier commit created or
            // the first node with its digest, which is never redirected.
            const mapping = try scratch.alloc(GraphRef, node_count);
            var deduplicated = LayoutGraph{};
            for (redirect, mapping) |redirected, *mapped| {
                if (redirected == null) mapped.* = .{ .local = try deduplicated.reserveNode(scratch) };
            }
            for (redirect, mapping) |redirected, *mapped| {
                mapped.* = translateGraphRef(mapping, redirected orelse continue);
            }
            try translateGraphNodes(scratch, working, mapping, &deduplicated);
            const second = try self.commitGraphUncached(scratch, &deduplicated);
            const layouts = try scratch.alloc(Idx, node_count);
            for (mapping, layouts) |mapped, *layout_idx| layout_idx.* = switch (mapped) {
                .canonical => |canonical| canonical,
                .local => |node_id| second[@backingInt(node_id)],
            };
            break :blk layouts;
        };

        for (committed) |layout_idx| {
            if (@backingInt(layout_idx) < layouts_before) continue;
            const entry = try self.recursive_commit_layouts.getOrPut(self.allocator, try self.contentDigest(layout_idx));
            if (entry.found_existing) {
                std.debug.assert(entry.value_ptr.* == layout_idx);
            } else {
                entry.value_ptr.* = layout_idx;
            }
        }
        if (std.debug.runtime_safety) try self.assertOneLayoutPerDigest(scratch, layouts_before, committed);
        return committed;
    }

    /// Debug-only check that no two layouts a recursive commit created and
    /// its committed layouts reach have the same content, including the
    /// recursion boxes the commit inserted, which are not graph nodes.
    fn assertOneLayoutPerDigest(
        self: *Self,
        scratch: Allocator,
        layouts_before: u64,
        committed: []const Idx,
    ) Allocator.Error!void {
        var by_digest = std.AutoHashMap(digest_mod.Digest, Idx).init(scratch);
        var visited = std.AutoHashMap(Idx, void).init(scratch);
        var stack: std.ArrayList(Idx) = .empty;
        for (committed) |root| {
            if (@backingInt(root) < layouts_before) continue;
            try stack.append(scratch, root);
            while (stack.pop()) |layout_idx| {
                if ((try visited.getOrPut(layout_idx)).found_existing) continue;
                const entry = try by_digest.getOrPut(try self.contentDigest(layout_idx));
                if (entry.found_existing) {
                    base.invariant(
                        "layout.Store invariant violated: a recursive commit gave one runtime representation layouts {d} and {d}",
                        .{ @backingInt(entry.value_ptr.*), @backingInt(layout_idx) },
                    );
                }
                entry.value_ptr.* = layout_idx;
                var children = digest_mod.Digests.Children.init(self, layout_idx);
                while (children.next()) |child| {
                    if (@backingInt(child) >= layouts_before) try stack.append(scratch, child);
                }
            }
        }
    }

    /// Commit a graph of uncommitted nodes, returning each node's value
    /// layout. The result and every temporary live in `scratch`.
    ///
    /// A node that reaches no cycle depends only on finished layouts, so it
    /// is interned directly. Only nodes that reach a cycle get a raw slot: a
    /// cyclic node's layout is referenced before it is finished, so its raw
    /// slot first holds a provisional layout with the same size, alignment,
    /// and contents as the finished one, and finalization later reads it
    /// through recursive boxes and back-edges.
    fn commitGraphUncached(self: *Self, scratch: Allocator, graph: *const LayoutGraph) std.mem.Allocator.Error![]Idx {
        const node_count = graph.nodes.items.len;
        const raw_layouts = try scratch.alloc(Idx, node_count);
        const value_layouts = try scratch.alloc(Idx, node_count);
        const resolved = try scratch.alloc(bool, node_count);
        const recursive_nodes = try scratch.alloc(bool, node_count);
        var component_ids = try LayoutComponentColumn.initFilled(scratch, node_count);
        const reaches_cycle = try scratch.alloc(bool, node_count);
        @memset(resolved, false);
        @memset(recursive_nodes, false);
        @memset(reaches_cycle, false);

        // Visit indices are issued from one, so zero marks an unvisited node.
        const unvisited: u32 = 0;
        const visit_index = try scratch.alloc(u32, graph.nodes.items.len);
        const lowlink = try scratch.alloc(u32, graph.nodes.items.len);
        const on_stack = try scratch.alloc(bool, graph.nodes.items.len);
        @memset(visit_index, unvisited);
        @memset(lowlink, 0);
        @memset(on_stack, false);

        var tarjan_stack = std.ArrayList(GraphNodeId).empty;

        const CycleFinder = struct {
            allocator: std.mem.Allocator,
            graph: *const LayoutGraph,
            edges: Edges,
            visit_index: []u32,
            lowlink: []u32,
            on_stack: []bool,
            stack: *std.ArrayList(GraphNodeId),
            recursive_nodes: []bool,
            component_ids: *LayoutComponentColumn,
            reaches_cycle: []bool,
            next_index: u32 = 1,
            next_component_id: u32 = 0,

            /// Which references the walk follows. `size` edges are the ones
            /// that place a child inline in its parent, and their cycles
            /// mark the recursive components whose slot edges get boxed.
            /// `all` adds pointer edges, and its components settle
            /// `reaches_cycle`.
            const Edges = enum { size, all };

            /// Set `reaches_cycle` for a popped component of the `all` walk,
            /// whose children outside it were popped and settled before it.
            fn settleReachesCycle(self_finder: *@This(), component: []const GraphNodeId) void {
                var reaches = component.len > 1;
                for (component) |member| {
                    if (reaches) break;
                    var children = GraphChildren.init(self_finder.graph, self_finder.graph.getNode(member));
                    while (children.next()) |child| {
                        if (child == member or self_finder.reaches_cycle[@backingInt(child)]) {
                            reaches = true;
                            break;
                        }
                    }
                }
                for (component) |member| self_finder.reaches_cycle[@backingInt(member)] = reaches;
            }

            fn markRecursiveComponent(self_finder: *@This(), component: []const GraphNodeId) void {
                const component_id = self_finder.next_component_id;
                self_finder.next_component_id += 1;

                for (component) |member| {
                    const index = @backingInt(member);
                    self_finder.recursive_nodes[index] = true;
                    self_finder.component_ids.set(index, @fromBackingInt(component_id));
                }

                var has_boxable_slot_edge = false;
                for (component) |member| {
                    switch (self_finder.graph.getNode(member)) {
                        .struct_ => |span| {
                            for (self_finder.graph.getFields(span)) |field| {
                                switch (field.child) {
                                    .canonical => {},
                                    .local => |child_id| {
                                        if (self_finder.component_ids.get(@backingInt(child_id)) == @as(LayoutComponentId, @fromBackingInt(component_id))) {
                                            has_boxable_slot_edge = true;
                                            break;
                                        }
                                    },
                                }
                            }
                        },
                        .tag_union => |span| {
                            for (self_finder.graph.getRefs(span)) |child| {
                                switch (child) {
                                    .canonical => {},
                                    .local => |child_id| {
                                        if (self_finder.component_ids.get(@backingInt(child_id)) != @as(LayoutComponentId, @fromBackingInt(component_id))) continue;
                                        if (boxesRecursiveSlotEdge(self_finder.graph, member, child_id)) {
                                            has_boxable_slot_edge = true;
                                            break;
                                        }
                                    },
                                }
                            }
                        },
                        .pending, .committed, .nominal, .box, .list, .closure, .erased_callable => {},
                    }
                }

                if (!has_boxable_slot_edge) {
                    base.invariant(
                        "layout.Store invariant violated: recursive layout SCC had no explicit slot edge to box at the shared LIR layout commit",
                        .{},
                    );
                }
            }

            fn hasSizeSelfEdge(self_finder: *@This(), node_id: GraphNodeId) bool {
                return switch (self_finder.graph.getNode(node_id)) {
                    .nominal => |child| switch (child) {
                        .canonical => false,
                        .local => |child_id| child_id == node_id,
                    },
                    .struct_ => |span| blk: {
                        for (self_finder.graph.getFields(span)) |field| {
                            switch (field.child) {
                                .canonical => {},
                                .local => |child_id| if (child_id == node_id) break :blk true,
                            }
                        }
                        break :blk false;
                    },
                    .tag_union => |span| blk: {
                        for (self_finder.graph.getRefs(span)) |child| {
                            switch (child) {
                                .canonical => {},
                                .local => |child_id| if (child_id == node_id) break :blk true,
                            }
                        }
                        break :blk false;
                    },
                    .pending, .committed, .box, .list, .closure, .erased_callable => false,
                };
            }

            /// A node of Tarjan's walk whose local size children are
            /// `walk_children[children_start..children_end]`.
            const WalkFrame = struct {
                node: GraphNodeId,
                children_start: usize,
                children_end: usize,
                next: usize,
            };

            /// Tarjan's walk from `start` on explicit frames, so the depth of
            /// the layout graph never becomes call depth.
            fn strongConnect(self_finder: *@This(), start: GraphNodeId) std.mem.Allocator.Error!void {
                const allocator = self_finder.allocator;
                var frames = std.ArrayList(WalkFrame).empty;
                defer frames.deinit(allocator);
                var walk_children = std.ArrayList(GraphNodeId).empty;
                defer walk_children.deinit(allocator);
                try self_finder.enterWalkNode(start, &frames, &walk_children);
                while (frames.items.len > 0) {
                    const frame = &frames.items[frames.items.len - 1];
                    const frame_index = @backingInt(frame.node);
                    if (frame.next < frame.children_end) {
                        const child_id = walk_children.items[frame.next];
                        frame.next += 1;
                        const child_index = @backingInt(child_id);
                        if (self_finder.visit_index[child_index] == unvisited) {
                            try self_finder.enterWalkNode(child_id, &frames, &walk_children);
                        } else if (self_finder.on_stack[child_index]) {
                            self_finder.lowlink[frame_index] = @min(self_finder.lowlink[frame_index], self_finder.visit_index[child_index]);
                        }
                        continue;
                    }
                    const finished = frames.pop().?;
                    walk_children.shrinkRetainingCapacity(finished.children_start);
                    try self_finder.finishWalkNode(finished.node);
                    if (frames.items.len > 0) {
                        const parent_index = @backingInt(frames.items[frames.items.len - 1].node);
                        const index = @backingInt(finished.node);
                        self_finder.lowlink[parent_index] = @min(self_finder.lowlink[parent_index], self_finder.lowlink[index]);
                    }
                }
            }

            fn enterWalkNode(
                self_finder: *@This(),
                node_id: GraphNodeId,
                frames: *std.ArrayList(WalkFrame),
                walk_children: *std.ArrayList(GraphNodeId),
            ) std.mem.Allocator.Error!void {
                const allocator = self_finder.allocator;
                const index = @backingInt(node_id);
                self_finder.visit_index[index] = self_finder.next_index;
                self_finder.lowlink[index] = self_finder.next_index;
                self_finder.next_index += 1;
                try self_finder.stack.append(allocator, node_id);
                self_finder.on_stack[index] = true;

                const children_start = walk_children.items.len;
                switch (self_finder.graph.getNode(node_id)) {
                    .nominal => |child| switch (child) {
                        .canonical => {},
                        .local => |child_id| try walk_children.append(allocator, child_id),
                    },
                    .box, .list, .closure => |child| switch (self_finder.edges) {
                        .size => {},
                        .all => switch (child) {
                            .canonical => {},
                            .local => |child_id| try walk_children.append(allocator, child_id),
                        },
                    },
                    .struct_ => |span| {
                        for (self_finder.graph.getFields(span)) |field| {
                            switch (field.child) {
                                .canonical => {},
                                .local => |child_id| try walk_children.append(allocator, child_id),
                            }
                        }
                    },
                    .tag_union => |span| {
                        for (self_finder.graph.getRefs(span)) |child| {
                            switch (child) {
                                .canonical => {},
                                .local => |child_id| try walk_children.append(allocator, child_id),
                            }
                        }
                    },
                    .pending, .committed, .erased_callable => {},
                }
                try frames.append(allocator, .{
                    .node = node_id,
                    .children_start = children_start,
                    .children_end = walk_children.items.len,
                    .next = children_start,
                });
            }

            fn finishWalkNode(self_finder: *@This(), node_id: GraphNodeId) std.mem.Allocator.Error!void {
                const index = @backingInt(node_id);
                if (self_finder.lowlink[index] != self_finder.visit_index[index]) return;

                var component = std.ArrayList(GraphNodeId).empty;
                defer component.deinit(self_finder.allocator);

                while (true) {
                    const member = self_finder.stack.pop() orelse unreachable; // node_id is still on Tarjan's stack because its lowlink equals its visit index
                    const member_index = @backingInt(member);
                    self_finder.on_stack[member_index] = false;
                    try component.append(self_finder.allocator, member);
                    if (member == node_id) break;
                }

                switch (self_finder.edges) {
                    .size => if (component.items.len > 1 or self_finder.hasSizeSelfEdge(node_id)) {
                        self_finder.markRecursiveComponent(component.items);
                    },
                    .all => self_finder.settleReachesCycle(component.items),
                }
            }
        };

        var cycle_finder = CycleFinder{
            .allocator = scratch,
            .graph = graph,
            .edges = .all,
            .visit_index = visit_index,
            .lowlink = lowlink,
            .on_stack = on_stack,
            .stack = &tarjan_stack,
            .recursive_nodes = recursive_nodes,
            .component_ids = &component_ids,
            .reaches_cycle = reaches_cycle,
        };

        for (graph.nodes.items, 0..) |_, i| {
            if (visit_index[i] == unvisited) {
                try cycle_finder.strongConnect(@fromBackingInt(@intCast(i)));
            }
        }

        var has_cycle = false;
        for (reaches_cycle) |reaches| has_cycle = has_cycle or reaches;
        if (has_cycle) {
            // Size cycles are cycles, so only a graph with a cycle can have them.
            @memset(visit_index, unvisited);
            @memset(lowlink, 0);
            cycle_finder.edges = .size;
            cycle_finder.next_index = 1;
            for (graph.nodes.items, 0..) |_, i| {
                if (visit_index[i] == unvisited) {
                    try cycle_finder.strongConnect(@fromBackingInt(@intCast(i)));
                }
            }
        }

        const FinalizeState = enum(u2) { unseen, active, done };
        const finalize_state = try scratch.alloc(FinalizeState, node_count);
        @memset(finalize_state, .unseen);
        const raw_used = try scratch.alloc(bool, node_count);
        @memset(raw_used, false);
        // The first explicit `.box` node over each non-nominal node, filled
        // while raw slots are reserved. A recursive slot edge to a node with
        // one reads that box node rather than minting a box of its own, so
        // `box(target)` has one layout in the commit.
        var box_node_of_target = try BoxNodeColumn.initFilled(scratch, node_count);

        const Finalizer = struct {
            store: *Self,
            capture_slots: *CaptureSlots,
            allocator: Allocator,
            graph: *const LayoutGraph,
            raw_layouts: []Idx,
            value_layouts: []Idx,
            finalize_state: []FinalizeState,
            raw_used: []bool,
            recursive_nodes: []bool,
            component_ids: LayoutComponentColumn.View,
            box_node_of_target: BoxNodeColumn.View,

            /// The layout of child `ref`, or the node that must be finalized
            /// first to produce it.
            const ChildLayout = union(enum) {
                layout: Idx,
                finalize: GraphNodeId,
            };

            /// A nominal wrapper's layout is its child's whether the parent
            /// stores the child or points at it, so a read looks through it:
            /// a parent on a cycle through the wrapper then reads the
            /// child's slot, and the wrapper never fills a slot of its own
            /// with a copy of the child's layout.
            fn childLayout(self_finalizer: *@This(), ref: GraphRef) ChildLayout {
                var current = ref;
                while (true) {
                    const node_id = switch (current) {
                        .canonical => |layout_idx| return .{ .layout = layout_idx },
                        .local => |node_id| node_id,
                    };
                    if (self_finalizer.graph.getNode(node_id) == .nominal) {
                        current = self_finalizer.graph.getNode(node_id).nominal;
                        continue;
                    }
                    const index = @backingInt(node_id);
                    return switch (self_finalizer.finalize_state[index]) {
                        .done => .{ .layout = self_finalizer.value_layouts[index] },
                        .active => blk: {
                            self_finalizer.raw_used[index] = true;
                            break :blk .{ .layout = self_finalizer.raw_layouts[index] };
                        },
                        .unseen => .{ .finalize = node_id },
                    };
                }
            }

            fn shouldBoxRecursiveSlotEdge(
                self_finalizer: *@This(),
                parent_id: GraphNodeId,
                child_ref: GraphRef,
            ) bool {
                const child_id = switch (child_ref) {
                    .canonical => return false,
                    .local => |id| id,
                };
                const parent_index = @backingInt(parent_id);
                const child_index = @backingInt(child_id);

                if (!self_finalizer.recursive_nodes[parent_index] or !self_finalizer.recursive_nodes[child_index]) {
                    return false;
                }
                if (self_finalizer.component_ids.get(parent_index) != self_finalizer.component_ids.get(child_index)) {
                    return false;
                }

                return boxesRecursiveSlotEdge(self_finalizer.graph, parent_id, child_id);
            }

            fn recursiveSlotTargetLayout(
                self_finalizer: *@This(),
                child_ref: GraphRef,
            ) Idx {
                var current = child_ref;
                while (true) {
                    const child_id = switch (current) {
                        .canonical => |layout_idx| return layout_idx,
                        .local => |child_id| child_id,
                    };
                    switch (self_finalizer.graph.getNode(child_id)) {
                        .nominal => |child| current = child,
                        .pending, .committed, .box, .list, .closure, .erased_callable, .struct_, .tag_union => {
                            // A finished node's raw slot is used only if a
                            // reference read it while the node was unfinished;
                            // later references take its value layout, so the
                            // node keeps exactly one layout.
                            const index = @backingInt(child_id);
                            if (self_finalizer.finalize_state[index] == .done) return self_finalizer.value_layouts[index];
                            self_finalizer.raw_used[index] = true;
                            return self_finalizer.raw_layouts[index];
                        },
                    }
                }
            }

            fn recursiveSlotLayout(
                self_finalizer: *@This(),
                child_ref: GraphRef,
            ) std.mem.Allocator.Error!Idx {
                return try self_finalizer.store.insertBox(self_finalizer.recursiveSlotTargetLayout(child_ref));
            }

            /// Finalize `root` and every node it needs first. Children are
            /// finalized before their parents; each node being finalized
            /// waits in a frame on an explicit stack, so layout nesting never
            /// becomes native call depth. Layouts are inserted in the order a
            /// direct recursive finalization inserted them.
            fn finalizeNode(self_finalizer: *@This(), start: GraphNodeId) std.mem.Allocator.Error!Idx {
                const root_index = @backingInt(start);
                switch (self_finalizer.finalize_state[root_index]) {
                    .done => return self_finalizer.value_layouts[root_index],
                    .active => {
                        self_finalizer.raw_used[root_index] = true;
                        return self_finalizer.raw_layouts[root_index];
                    },
                    .unseen => {},
                }
                const allocator = self_finalizer.allocator;
                const Frame = struct {
                    node_id: GraphNodeId,
                    /// Child layouts finalized so far, in order.
                    children: std.ArrayList(Idx) = .empty,
                };
                var frames: std.ArrayList(Frame) = .empty;
                defer {
                    for (frames.items) |*frame| frame.children.deinit(allocator);
                    frames.deinit(allocator);
                }
                self_finalizer.finalize_state[root_index] = .active;
                try frames.append(allocator, .{ .node_id = start });
                var input: ?Idx = null;
                while (true) {
                    const frame = &frames.items[frames.items.len - 1];
                    if (input) |child| try frame.children.append(allocator, child);
                    input = null;
                    const node_id = frame.node_id;
                    const node = self_finalizer.graph.getNode(node_id);
                    // The next child to read.
                    const next: ?GraphRef = switch (node) {
                        .pending, .committed => unreachable, // commitGraph builds this working graph with committed leaves as canonical refs and every reserved node filled
                        .nominal, .box, .list, .closure => |child| if (frame.children.items.len == 0) child else null,
                        .erased_callable => null,
                        .struct_ => |span| blk: {
                            const graph_fields = self_finalizer.graph.getFields(span);
                            while (frame.children.items.len < graph_fields.len) {
                                const field = graph_fields[frame.children.items.len];
                                if (!self_finalizer.shouldBoxRecursiveSlotEdge(node_id, field.child)) break :blk field.child;
                                if (explicitBoxNode(self_finalizer.graph, self_finalizer.box_node_of_target, field.child)) |box_node| break :blk .{ .local = box_node };
                                try frame.children.append(allocator, try self_finalizer.recursiveSlotLayout(field.child));
                            }
                            break :blk null;
                        },
                        .tag_union => |span| blk: {
                            const graph_refs = self_finalizer.graph.getRefs(span);
                            while (frame.children.items.len < graph_refs.len) {
                                const variant_ref = graph_refs[frame.children.items.len];
                                if (!self_finalizer.shouldBoxRecursiveSlotEdge(node_id, variant_ref)) break :blk variant_ref;
                                if (explicitBoxNode(self_finalizer.graph, self_finalizer.box_node_of_target, variant_ref)) |box_node| break :blk .{ .local = box_node };
                                try frame.children.append(allocator, try self_finalizer.recursiveSlotLayout(variant_ref));
                            }
                            break :blk null;
                        },
                    };
                    if (next) |child| {
                        switch (self_finalizer.childLayout(child)) {
                            .layout => |layout_idx| input = layout_idx,
                            .finalize => |child_id| {
                                self_finalizer.finalize_state[@backingInt(child_id)] = .active;
                                try frames.append(allocator, .{ .node_id = child_id });
                            },
                        }
                        continue;
                    }

                    const children = frame.children.items;
                    const index = @backingInt(node_id);
                    const value_layout = switch (node) {
                        .pending, .committed => unreachable, // commitGraph builds this working graph with committed leaves as canonical refs and every reserved node filled
                        .nominal => children[0],
                        .box => blk_box: {
                            const box_layout = if (self_finalizer.store.isZeroSized(self_finalizer.store.getLayout(children[0])))
                                Layout.boxOfZst()
                            else
                                Layout.box(children[0]);
                            // A box read before it finished keeps its raw slot,
                            // so it fills that slot rather than interning a
                            // second layout of the same content.
                            if (self_finalizer.raw_used[index]) {
                                self_finalizer.store.setCommitLayout(self_finalizer.raw_layouts[index], box_layout);
                                break :blk_box self_finalizer.raw_layouts[index];
                            }
                            break :blk_box try self_finalizer.store.insertLayout(box_layout);
                        },
                        .list => if (self_finalizer.store.isZeroSized(self_finalizer.store.getLayout(children[0])))
                            try self_finalizer.store.insertLayout(Layout.listOfZst())
                        else
                            try self_finalizer.store.insertList(children[0]),
                        .closure => try self_finalizer.store.insertLayout(Layout.closure(children[0])),
                        .erased_callable => try self_finalizer.store.insertErasedCallable(),
                        .struct_ => |span| blk_struct: {
                            const graph_fields = self_finalizer.graph.getFields(span);
                            if (graph_fields.len == 0) break :blk_struct .zst;
                            const fields = try allocator.alloc(StructField, graph_fields.len);
                            defer allocator.free(fields);
                            for (graph_fields, children, fields) |field, field_layout, *out| out.* = .{
                                .index = field.index,
                                .layout = try self_finalizer.store.fieldSlotLayout(self_finalizer.capture_slots, field, field_layout),
                                .is_padding = field.is_padding,
                            };
                            break :blk_struct if (span.order == .declared)
                                try self_finalizer.store.putNominalStructFields(fields)
                            else
                                try self_finalizer.store.putStructFields(fields);
                        },
                        .tag_union => try self_finalizer.store.putTagUnion(children),
                    };

                    if (self_finalizer.raw_used[index] and value_layout != self_finalizer.raw_layouts[index]) {
                        self_finalizer.store.setCommitLayout(
                            self_finalizer.raw_layouts[index],
                            self_finalizer.store.getLayout(value_layout),
                        );
                        self_finalizer.value_layouts[index] = self_finalizer.raw_layouts[index];
                    } else {
                        self_finalizer.value_layouts[index] = value_layout;
                    }
                    self_finalizer.finalize_state[index] = .done;
                    var finished = frames.pop().?;
                    finished.children.deinit(allocator);
                    if (frames.items.len == 0) return self_finalizer.value_layouts[index];
                    input = self_finalizer.value_layouts[index];
                }
            }
        };

        var capture_slots = CaptureSlots.init(scratch);
        defer capture_slots.deinit();
        var finalizer = Finalizer{
            .store = self,
            .capture_slots = &capture_slots,
            .allocator = scratch,
            .graph = graph,
            .raw_layouts = raw_layouts,
            .value_layouts = value_layouts,
            .finalize_state = finalize_state,
            .raw_used = raw_used,
            .recursive_nodes = recursive_nodes,
            .component_ids = component_ids.view(),
            .box_node_of_target = box_node_of_target.view(),
        };

        // A node that reaches no cycle reads no raw slot, and neither does
        // any node it reaches.
        for (reaches_cycle, 0..) |reaches, i| {
            if (!reaches) _ = try finalizer.finalizeNode(@fromBackingInt(@intCast(i)));
        }
        if (!has_cycle) return value_layouts;
        for (reaches_cycle, 0..) |reaches, i| {
            if (reaches) continue;
            raw_layouts[i] = value_layouts[i];
            resolved[i] = true;
        }

        const layouts_start = self.layouts.len();
        for (graph.nodes.items, reaches_cycle, 0..) |node, reaches, i| {
            if (!reaches) continue;
            // A box over a node on a cycle reaches that cycle itself, so this
            // loop sees every box a recursive slot edge can read.
            switch (node) {
                .box => |child| switch (RecursiveGraphAnalysis.resolveNominalRef(graph, child)) {
                    .canonical => {},
                    .local => |target_id| {
                        const target_index = @backingInt(target_id);
                        if (!box_node_of_target.isPresent(target_index)) box_node_of_target.set(target_index, @fromBackingInt(@intCast(i)));
                    },
                },
                .pending, .committed, .nominal, .list, .closure, .erased_callable, .struct_, .tag_union => {},
            }
            raw_layouts[i] = try self.reserveLayout(switch (node) {
                .pending, .committed => unreachable, // commitGraph builds this working graph with committed leaves as canonical refs and every reserved node filled
                .nominal, .struct_, .tag_union => Layout.zst(),
                .box => Layout.box(.zst),
                .list => Layout.list(.zst),
                .closure => Layout.closure(.zst),
                .erased_callable => Layout.erasedCallable(),
            });
            value_layouts[i] = raw_layouts[i];
        }

        const Resolver = struct {
            store: *Self,
            capture_slots: *CaptureSlots,
            allocator: Allocator,
            graph: *const LayoutGraph,
            raw_layouts: []Idx,
            value_layouts: []Idx,
            resolved: []bool,
            /// How many of each node's leading children a try has found
            /// ready. A ready child stays ready, so the next try resumes at
            /// the first one that was not, and each child is checked a
            /// constant number of times however often its parent is tried.
            ready_children: []u32,
            recursive_nodes: []bool,
            component_ids: LayoutComponentColumn.View,
            box_node_of_target: BoxNodeColumn.View,

            /// Whether a struct or tag union child is one its parent must
            /// wait on: a child reached through a recursion box never is.
            fn isChildReady(self_resolver: *@This(), parent_id: GraphNodeId, child_ref: GraphRef) bool {
                countWork(&work_counts.commit_graph_child_checks);
                return self_resolver.shouldBoxRecursiveSlotEdge(parent_id, child_ref) or self_resolver.isSlotReady(child_ref);
            }

            fn valueIdx(self_resolver: *@This(), ref: GraphRef) Idx {
                return switch (ref) {
                    .canonical => |layout_idx| layout_idx,
                    .local => |node_id| self_resolver.value_layouts[@backingInt(node_id)],
                };
            }

            fn pointerTargetLayout(
                self_resolver: *@This(),
                child_ref: GraphRef,
            ) Idx {
                var current = child_ref;
                while (true) {
                    const child_id = switch (current) {
                        .canonical => |layout_idx| return layout_idx,
                        .local => |child_id| child_id,
                    };
                    switch (self_resolver.graph.getNode(child_id)) {
                        .nominal => |child| current = child,
                        .pending, .committed, .box, .list, .closure, .erased_callable, .struct_, .tag_union => return self_resolver.raw_layouts[@backingInt(child_id)],
                    }
                }
            }

            fn isValueReady(self_resolver: *@This(), ref: GraphRef) bool {
                return switch (ref) {
                    .canonical => true,
                    .local => |node_id| self_resolver.resolved[@backingInt(node_id)],
                };
            }

            fn isSlotReady(self_resolver: *@This(), ref: GraphRef) bool {
                return switch (ref) {
                    .canonical => true,
                    .local => |node_id| blk: {
                        const index = @backingInt(node_id);
                        if (self_resolver.resolved[index]) break :blk true;
                        break :blk switch (self_resolver.graph.getNode(node_id)) {
                            .box, .list, .closure, .erased_callable => true,
                            .pending, .committed, .nominal, .struct_, .tag_union => false,
                        };
                    },
                };
            }

            fn isKnownZeroSized(self_resolver: *@This(), ref: GraphRef) bool {
                return switch (ref) {
                    .canonical => |layout_idx| self_resolver.store.isZeroSized(self_resolver.store.getLayout(layout_idx)),
                    .local => |node_id| blk: {
                        if (!self_resolver.resolved[@backingInt(node_id)]) break :blk false;
                        const layout_idx = self_resolver.value_layouts[@backingInt(node_id)];
                        break :blk self_resolver.store.isZeroSized(self_resolver.store.getLayout(layout_idx));
                    },
                };
            }

            fn shouldBoxRecursiveSlotEdge(
                self_resolver: *@This(),
                parent_id: GraphNodeId,
                child_ref: GraphRef,
            ) bool {
                const child_id = switch (child_ref) {
                    .canonical => return false,
                    .local => |id| id,
                };
                const parent_index = @backingInt(parent_id);
                const child_index = @backingInt(child_id);

                if (!self_resolver.recursive_nodes[parent_index] or !self_resolver.recursive_nodes[child_index]) {
                    return false;
                }
                if (self_resolver.component_ids.get(parent_index) != self_resolver.component_ids.get(child_index)) {
                    return false;
                }

                return boxesRecursiveSlotEdge(self_resolver.graph, parent_id, child_id);
            }

            fn recursiveSlotTargetLayout(
                self_resolver: *@This(),
                child_ref: GraphRef,
            ) Idx {
                return self_resolver.pointerTargetLayout(child_ref);
            }

            /// The target's explicit box node, whose raw slot is ready from
            /// the start, or else a box minted over the target's raw slot.
            fn recursiveSlotLayout(
                self_resolver: *@This(),
                child_ref: GraphRef,
            ) std.mem.Allocator.Error!Idx {
                if (explicitBoxNode(self_resolver.graph, self_resolver.box_node_of_target, child_ref)) |box_node| {
                    return self_resolver.raw_layouts[@backingInt(box_node)];
                }
                return try self_resolver.store.insertBox(self_resolver.recursiveSlotTargetLayout(child_ref));
            }

            fn tryResolveNode(self_resolver: *@This(), node_id: GraphNodeId) std.mem.Allocator.Error!bool {
                const index = @backingInt(node_id);
                if (self_resolver.resolved[index]) return false;

                switch (self_resolver.graph.getNode(node_id)) {
                    .pending, .committed => unreachable, // commitGraph builds this working graph with committed leaves as canonical refs and every reserved node filled
                    .nominal => |child| {
                        countWork(&work_counts.commit_graph_child_checks);
                        if (!self_resolver.isValueReady(child)) return false;
                        const child_value_idx = self_resolver.valueIdx(child);
                        self_resolver.store.setCommitLayout(
                            self_resolver.raw_layouts[index],
                            self_resolver.store.getLayout(child_value_idx),
                        );
                        self_resolver.value_layouts[index] = child_value_idx;
                    },
                    .box => |child| {
                        const child_idx = self_resolver.pointerTargetLayout(child);
                        const child_is_zst = self_resolver.isKnownZeroSized(child);
                        self_resolver.store.setCommitLayout(
                            self_resolver.raw_layouts[index],
                            if (child_is_zst) Layout.boxOfZst() else Layout.box(child_idx),
                        );
                    },
                    .list => |child| {
                        const child_idx = self_resolver.pointerTargetLayout(child);
                        const child_is_zst = self_resolver.isKnownZeroSized(child);
                        self_resolver.store.setCommitLayout(
                            self_resolver.raw_layouts[index],
                            if (child_is_zst) Layout.listOfZst() else Layout.list(child_idx),
                        );
                    },
                    .closure => |child| {
                        self_resolver.store.setCommitLayout(
                            self_resolver.raw_layouts[index],
                            Layout.closure(self_resolver.pointerTargetLayout(child)),
                        );
                    },
                    .erased_callable => {
                        self_resolver.store.setCommitLayout(
                            self_resolver.raw_layouts[index],
                            Layout.erasedCallable(),
                        );
                    },
                    .struct_ => |span| {
                        const graph_fields = self_resolver.graph.getFields(span);
                        if (graph_fields.len == 0) {
                            self_resolver.store.setCommitLayout(self_resolver.raw_layouts[index], Layout.zst());
                        } else {
                            const ready = &self_resolver.ready_children[index];
                            while (ready.* < graph_fields.len) : (ready.* += 1) {
                                if (!self_resolver.isChildReady(node_id, graph_fields[ready.*].child)) return false;
                            }

                            var fields = std.ArrayList(StructField).empty;
                            defer fields.deinit(self_resolver.allocator);
                            try fields.ensureTotalCapacity(self_resolver.allocator, graph_fields.len);

                            for (graph_fields) |field| {
                                const field_layout = if (self_resolver.shouldBoxRecursiveSlotEdge(node_id, field.child))
                                    try self_resolver.recursiveSlotLayout(field.child)
                                else
                                    self_resolver.valueIdx(field.child);
                                fields.appendAssumeCapacity(.{
                                    .index = field.index,
                                    .layout = try self_resolver.store.fieldSlotLayout(self_resolver.capture_slots, field, field_layout),
                                    .is_padding = field.is_padding,
                                });
                            }

                            self_resolver.store.setCommitLayout(
                                self_resolver.raw_layouts[index],
                                try self_resolver.store.buildUninternedStructLayout(fields.items, span.order),
                            );
                        }
                    },
                    .tag_union => |span| {
                        const graph_refs = self_resolver.graph.getRefs(span);
                        if (graph_refs.len == 0) {
                            self_resolver.store.setCommitLayout(self_resolver.raw_layouts[index], Layout.zst());
                        } else {
                            const ready = &self_resolver.ready_children[index];
                            while (ready.* < graph_refs.len) : (ready.* += 1) {
                                if (!self_resolver.isChildReady(node_id, graph_refs[ready.*])) return false;
                            }

                            var variants = std.ArrayList(Idx).empty;
                            defer variants.deinit(self_resolver.allocator);
                            try variants.ensureTotalCapacity(self_resolver.allocator, graph_refs.len);

                            for (graph_refs) |variant_ref| {
                                const variant_layout = if (self_resolver.shouldBoxRecursiveSlotEdge(node_id, variant_ref))
                                    try self_resolver.recursiveSlotLayout(variant_ref)
                                else
                                    self_resolver.valueIdx(variant_ref);
                                variants.appendAssumeCapacity(variant_layout);
                            }

                            self_resolver.store.setCommitLayout(
                                self_resolver.raw_layouts[index],
                                try self_resolver.store.buildUninternedTagUnionLayout(variants.items),
                            );
                        }
                    },
                }

                self_resolver.resolved[index] = true;
                return true;
            }
        };

        const ready_children = try scratch.alloc(u32, node_count);
        @memset(ready_children, 0);
        var resolver = Resolver{
            .store = self,
            .capture_slots = &capture_slots,
            .allocator = scratch,
            .graph = graph,
            .raw_layouts = raw_layouts,
            .value_layouts = value_layouts,
            .resolved = resolved,
            .ready_children = ready_children,
            .recursive_nodes = recursive_nodes,
            .component_ids = component_ids.view(),
            .box_node_of_target = box_node_of_target.view(),
        };

        // A node resolves once the children it waits on have, so each node is
        // tried once and then again only when one of its children resolves.
        // The parents of each node that reaches a cycle, as one flat list
        // indexed by `parent_starts`; the other nodes are already resolved.
        const parent_starts = try scratch.alloc(u32, node_count + 1);
        @memset(parent_starts, 0);
        for (graph.nodes.items, reaches_cycle) |node, reaches| {
            if (!reaches) continue;
            var children = GraphChildren.init(graph, node);
            while (children.next()) |child| parent_starts[@backingInt(child) + 1] += 1;
        }
        for (1..parent_starts.len) |i| parent_starts[i] += parent_starts[i - 1];
        const parents = try scratch.alloc(GraphNodeId, parent_starts[node_count]);
        const parent_fill = try scratch.dupe(u32, parent_starts[0..node_count]);
        for (graph.nodes.items, reaches_cycle, 0..) |node, reaches, i| {
            if (!reaches) continue;
            var children = GraphChildren.init(graph, node);
            while (children.next()) |child| {
                const slot = &parent_fill[@backingInt(child)];
                parents[slot.*] = @fromBackingInt(@intCast(i));
                slot.* += 1;
            }
        }

        // The working graph reserves children after their parents, so
        // trying the highest ids first resolves most nodes on their first try.
        var pending = try std.ArrayList(GraphNodeId).initCapacity(scratch, node_count);
        for (reaches_cycle, 0..) |reaches, i| {
            if (reaches) pending.appendAssumeCapacity(@fromBackingInt(@intCast(i)));
        }
        while (pending.pop()) |node_id| {
            if (!try resolver.tryResolveNode(node_id)) continue;
            const index = @backingInt(node_id);
            for (parents[parent_starts[index]..parent_starts[index + 1]]) |parent| {
                if (!resolved[@backingInt(parent)]) try pending.append(scratch, parent);
            }
        }

        for (resolved, 0..) |done, i| {
            if (!done) {
                base.invariant(
                    "layout.Store invariant violated: logical graph node {d} remained unresolved during the shared LIR layout commit",
                    .{i},
                );
            }
        }

        for (graph.nodes.items, 0..) |_, i| {
            const finalized = try finalizer.finalizeNode(@fromBackingInt(@intCast(i)));
            std.debug.assert(finalized == value_layouts[i]);
        }

        for (reaches_cycle, 0..) |reaches, i| {
            if (reaches) self.setCommitLayout(raw_layouts[i], self.getLayout(value_layouts[i]));
        }

        for (reaches_cycle, 0..) |reaches, i| {
            if (reaches and value_layouts[i] == raw_layouts[i]) {
                try self.publishExistingLayoutInternKey(raw_layouts[i]);
            }
        }

        // Raw slots changed after layouts reaching them were reserved, so
        // every layout this phase reserved resolves its list layout from
        // the finished contents.
        const layouts_end: usize = @intCast(self.layouts.len());
        for (@as(usize, @intCast(layouts_start))..layouts_end) |i| {
            const idx: Idx = @fromBackingInt(@intCast(i));
            self.resolved_list_layouts.items()[i] = .of(self.computeResolvedListLayoutIdx(idx));
        }
        try self.settleLayoutFacts(scratch, @intCast(layouts_start));

        return value_layouts;
    }

    /// Settle the facts of every layout from `first` on. Only those layouts
    /// are walked: an earlier layout was finished before any of them existed,
    /// so it reaches none of them, lies on no cycle with them, and has its
    /// own facts settled.
    fn settleLayoutFacts(self: *Self, scratch: Allocator, first: usize) Allocator.Error!void {
        const count = @as(usize, @intCast(self.layouts.len())) - first;
        if (count == 0) return;
        // Visit indices are issued from one, so zero marks an unvisited node.
        const unvisited: u32 = 0;
        const visit_index = try scratch.alloc(u32, count);
        const lowlink = try scratch.alloc(u32, count);
        const on_stack = try scratch.alloc(bool, count);
        const names_itself = try scratch.alloc(bool, count);
        @memset(visit_index, unvisited);
        @memset(on_stack, false);
        @memset(names_itself, false);

        const Visit = struct { node: u32, children: digest_mod.Digests.Children };
        var visits = std.ArrayList(Visit).empty;
        var component_stack = std.ArrayList(u32).empty;
        var next_index: u32 = 1;
        const facts = self.layout_facts.items();

        for (0..count) |root| {
            if (visit_index[root] != unvisited) continue;
            try visits.append(scratch, .{ .node = @intCast(root), .children = undefined });
            var entering = true;
            while (visits.items.len != 0) {
                const visit = &visits.items[visits.items.len - 1];
                const node = visit.node;
                if (entering) {
                    visit.children = digest_mod.Digests.Children.init(self, @fromBackingInt(@intCast(first + node)));
                    facts[first + node] = .{ .holds_hole = visit.children.layout.tag == .hole };
                    visit_index[node] = next_index;
                    lowlink[node] = next_index;
                    next_index += 1;
                    on_stack[node] = true;
                    try component_stack.append(scratch, node);
                    entering = false;
                }
                if (visit.children.next()) |child_idx| {
                    const child_raw: usize = @intCast(@backingInt(child_idx));
                    if (child_raw < first) {
                        if (facts[child_raw].holds_hole) facts[first + node].holds_hole = true;
                        continue;
                    }
                    const child: u32 = @intCast(child_raw - first);
                    if (child == node) names_itself[node] = true;
                    if (visit_index[child] == unvisited) {
                        try visits.append(scratch, .{ .node = child, .children = undefined });
                        entering = true;
                    } else if (on_stack[child]) {
                        lowlink[node] = @min(lowlink[node], visit_index[child]);
                    } else if (facts[child_raw].holds_hole) {
                        facts[first + node].holds_hole = true;
                    }
                    continue;
                }
                _ = visits.pop();
                if (visits.items.len != 0) {
                    const parent = visits.items[visits.items.len - 1].node;
                    lowlink[parent] = @min(lowlink[parent], lowlink[node]);
                    if (facts[first + node].holds_hole) facts[first + parent].holds_hole = true;
                }
                if (lowlink[node] != visit_index[node]) continue;
                // `node` roots a strongly connected component: everything
                // above it on the component stack, and itself.
                var component_start = component_stack.items.len - 1;
                while (component_stack.items[component_start] != node) component_start -= 1;
                const component = component_stack.items[component_start..];
                const cyclic = component.len > 1 or names_itself[node];
                // Each member recorded the holes it reaches outside its back
                // edges, and the members reach one another, so they hold a
                // hole together.
                const holds_hole = for (component) |member| {
                    if (facts[first + member].holds_hole) break true;
                } else false;
                for (component) |member| {
                    on_stack[member] = false;
                    facts[first + member] = .{ .on_cycle = cyclic, .holds_hole = holds_hole };
                }
                component_stack.shrinkRetainingCapacity(component_start);
            }
        }
    }

    /// Whether a value of this layout can hold, at some depth, another value
    /// of the same layout.
    pub fn layoutOnCycle(self: *const Self, idx: Idx) bool {
        return self.layout_facts.items()[@backingInt(idx)].on_cycle;
    }

    /// Create a struct layout representing the sequential layout of closure captures.
    /// Captures are stored with alignment padding between them, like struct fields.
    pub fn putCaptureStruct(self: *Self, capture_layout_idxs: []const Idx) std.mem.Allocator.Error!Idx {
        var temp_fields = std.ArrayList(StructField).empty;
        defer temp_fields.deinit(self.allocator);

        for (capture_layout_idxs, 0..) |cap_idx, i| {
            try temp_fields.append(self.allocator, .{ .index = @intCast(i), .layout = cap_idx });
        }

        return self.internStructShape(try self.measureStructFields(temp_fields.items), temp_fields.items);
    }

    pub fn getLayout(self: *const Self, idx: Idx) Layout {
        return self.layouts.get(@fromBackingInt(@intCast(@backingInt(idx)))).*;
    }

    pub fn layoutCount(self: *const Self) usize {
        return @intCast(self.layouts.len());
    }

    pub fn getStructData(self: *const Self, idx: StructIdx) *const StructData {
        return self.struct_data.get(@fromBackingInt(@intCast(idx.int_idx)));
    }

    pub fn getTagUnionData(self: *const Self, idx: TagUnionIdx) *const TagUnionData {
        return self.tag_union_data.get(@fromBackingInt(@intCast(idx.int_idx)));
    }

    pub fn getTagUnionVariants(self: *const Self, data: *const TagUnionData) TagUnionVariant.SafeMultiList.Slice {
        return self.tag_union_variants.sliceRange(data.getVariants());
    }

    /// Get bundled information about a list layout's element
    pub fn getListInfo(self: *const Self, layout: Layout) ListInfo {
        std.debug.assert(layout.tag == .list or layout.tag == .list_of_zst);
        const elem_layout_idx: Idx = if (layout.tag == .list) layout.getIdx() else .zst;
        const elem_layout = self.getLayout(elem_layout_idx);
        return ListInfo{
            .elem_layout_idx = elem_layout_idx,
            .elem_layout = elem_layout,
            .elem_size = self.layoutSize(elem_layout),
            .elem_alignment = @intCast(elem_layout.alignment(self.targetUsize()).toByteUnits()),
            .contains_refcounted = self.layoutContainsRefcounted(elem_layout),
        };
    }

    /// Whether a value of layout `actual` can stand where layout `expected` is
    /// required (design.md "Specialization By Demand"): the two are equal, or
    /// `expected` is a list or box of holes and `actual` a list or box of
    /// sized items, or both are lists or boxes whose items accept, or both are
    /// structs of the same shape whose fields accept pairwise. A demand-shaped
    /// procedure reads a list or box that holds a hole only as its header,
    /// which every element type shares, and such headers have one size and
    /// alignment whatever their items are, so accepting items have one size
    /// and alignment too. A tag union never crosses a demand-shaped call (its
    /// row joins where values flow), so an unequal tag union is not accepted.
    pub fn acceptsAtHoles(self: *const Self, allocator: std.mem.Allocator, actual: Idx, expected: Idx) std.mem.Allocator.Error!bool {
        var pending: std.ArrayList([2]Idx) = .empty;
        defer pending.deinit(allocator);
        // Interned structs share their field layouts, so far fewer distinct
        // pairs than paths can lead to the leaves; each pair is compared once.
        var queued: std.AutoHashMapUnmanaged([2]Idx, void) = .empty;
        defer queued.deinit(allocator);
        try pending.append(allocator, .{ actual, expected });
        while (pending.pop()) |pair| {
            countWork(&work_counts.accepts_at_holes_pairs);
            if (pair[0] == pair[1]) continue;
            // Interning gives equal layouts one index, so unequal ones agree
            // only where the expected one holds a hole.
            if (!self.layoutHoldsHole(pair[1])) return false;
            const actual_layout = self.getLayout(pair[0]);
            const expected_layout = self.getLayout(pair[1]);
            switch (expected_layout.tag) {
                // A list or box of zero-sized items has a runtime
                // representation of its own, which a hole never stands for.
                .list, .box => {
                    if (actual_layout.tag != expected_layout.tag) return false;
                    if (self.getLayout(expected_layout.getIdx()).tag == .hole) continue;
                    const item_pair: [2]Idx = .{ actual_layout.getIdx(), expected_layout.getIdx() };
                    if ((try queued.getOrPut(allocator, item_pair)).found_existing) continue;
                    try pending.append(allocator, item_pair);
                },
                .struct_ => {
                    if (actual_layout.tag != .struct_) return false;
                    const expected_fields = self.struct_fields.sliceRange(self.getStructData(expected_layout.getStruct().idx).getFields());
                    const actual_fields = self.struct_fields.sliceRange(self.getStructData(actual_layout.getStruct().idx).getFields());
                    if (expected_fields.len != actual_fields.len) return false;
                    for (0..expected_fields.len) |index| {
                        const expected_field = expected_fields.get(index);
                        const actual_field = actual_fields.get(index);
                        if (expected_field.index != actual_field.index or expected_field.is_padding != actual_field.is_padding) return false;
                        const field_pair: [2]Idx = .{ actual_field.layout, expected_field.layout };
                        if (field_pair[0] == field_pair[1]) continue;
                        if ((try queued.getOrPut(allocator, field_pair)).found_existing) continue;
                        try pending.append(allocator, field_pair);
                    }
                },
                .scalar, .box_of_zst, .list_of_zst, .closure, .erased_callable, .zst, .ptr, .hole, .tag_union, .dynamic => return false,
            }
        }
        return true;
    }

    /// Whether this layout reaches a demand hole: it is the hole itself, or a
    /// layout it names, at any depth, is one. No refcount plan exists for a
    /// value of such a layout; the procedures that hold one borrow it
    /// (design.md "Specialization By Demand").
    pub fn layoutHoldsHole(self: *const Self, layout_idx: Idx) bool {
        return self.layout_facts.items()[@backingInt(layout_idx)].holds_hole;
    }

    /// Whether ARC counts references held by a value of this layout: it
    /// contains refcounted data and holds no demand hole. A value holding a
    /// hole is plain bytes to every procedure that has one, and the caller
    /// keeps the units behind it (design.md "Specialization By Demand").
    pub fn layoutIsCounted(self: *const Self, layout_idx: Idx) bool {
        return self.layoutContainsRefcounted(self.getLayout(layout_idx)) and !self.layoutHoldsHole(layout_idx);
    }

    /// Whether a value of this layout is a sequence, a closed list or a
    /// string: inline words that state its length and name the allocation
    /// holding its contents. A copy of those words still states the length
    /// once the allocation is gone (design.md "Constraints Per Statement
    /// Form").
    pub fn layoutIsSequence(self: *const Self, layout_idx: Idx) bool {
        const l = self.getLayout(layout_idx);
        return switch (l.tag) {
            .list, .list_of_zst => true,
            .scalar => l.getScalar().tag == .str,
            .ptr, .box, .box_of_zst, .erased_callable, .zst, .hole, .dynamic, .struct_, .tag_union, .closure => false,
        };
    }

    /// `layoutHoldsHole` from the layout's contents, whose own facts are
    /// settled.
    fn reachesHole(self: *const Self, layout_idx: Idx) bool {
        if (self.getLayout(layout_idx).tag == .hole) return true;
        var children = digest_mod.Digests.Children.init(self, layout_idx);
        while (children.next()) |child| {
            if (self.layoutHoldsHole(child)) return true;
        }
        return false;
    }

    pub fn runtimeRepresentationLayoutIdx(self: *const Self, layout_idx: Idx) Idx {
        var current = layout_idx;
        while (true) {
            const layout_val = self.getLayout(current);
            if (layout_val.tag != .closure) return current;
            current = layout_val.getClosure().captures_layout_idx;
        }
    }

    pub fn builtinListAbi(self: *const Self, list_layout_idx: Idx) BuiltinListAbi {
        const list_layout = self.getLayout(list_layout_idx);
        std.debug.assert(list_layout.tag == .list or list_layout.tag == .list_of_zst);
        const info = self.getListInfo(list_layout);
        // A list of holes is a list header whose items no code reads.
        const runtime_elem_layout_idx = if (list_layout.tag == .list and info.elem_layout.tag != .hole)
            self.runtimeRepresentationLayoutIdx(info.elem_layout_idx)
        else
            null;
        const runtime_elem_layout = if (runtime_elem_layout_idx) |idx| self.getLayout(idx) else info.elem_layout;

        return .{
            .elem_layout_idx = runtime_elem_layout_idx,
            .elem_layout = runtime_elem_layout,
            .elem_size = if (runtime_elem_layout_idx != null) self.layoutSize(runtime_elem_layout) else 0,
            .elem_alignment = if (runtime_elem_layout_idx != null)
                @intCast(runtime_elem_layout.alignment(self.targetUsize()).toByteUnits())
            else
                1,
            .contains_refcounted = if (runtime_elem_layout_idx != null) self.layoutContainsRefcounted(runtime_elem_layout) else false,
        };
    }

    pub fn builtinBoxAbi(self: *const Self, box_layout_idx: Idx) BuiltinBoxAbi {
        const box_layout = self.getLayout(box_layout_idx);
        std.debug.assert(box_layout.tag == .box or box_layout.tag == .box_of_zst);
        const info = self.getBoxInfo(box_layout);
        const runtime_elem_layout_idx = if (box_layout.tag == .box and info.elem_layout.tag != .hole)
            self.runtimeRepresentationLayoutIdx(info.elem_layout_idx)
        else
            null;
        const runtime_elem_layout = if (runtime_elem_layout_idx) |idx| self.getLayout(idx) else info.elem_layout;

        return .{
            .elem_layout_idx = runtime_elem_layout_idx,
            .elem_layout = runtime_elem_layout,
            .elem_size = if (runtime_elem_layout_idx != null) self.layoutSize(runtime_elem_layout) else 0,
            .elem_alignment = if (runtime_elem_layout_idx != null)
                @intCast(runtime_elem_layout.alignment(self.targetUsize()).toByteUnits())
            else
                1,
            .contains_refcounted = if (runtime_elem_layout_idx != null) self.layoutContainsRefcounted(runtime_elem_layout) else false,
        };
    }

    /// Get bundled information about a box layout's element
    pub fn getBoxInfo(self: *const Self, layout: Layout) BoxInfo {
        std.debug.assert(layout.tag == .box or layout.tag == .box_of_zst);
        const elem_layout_idx: Idx = if (layout.tag == .box) layout.getIdx() else .zst;
        const elem_layout = self.getLayout(elem_layout_idx);
        return BoxInfo{
            .elem_layout_idx = elem_layout_idx,
            .elem_layout = elem_layout,
            .elem_size = self.layoutSize(elem_layout),
            .elem_alignment = @intCast(elem_layout.alignment(self.targetUsize()).toByteUnits()),
            .contains_refcounted = self.layoutContainsRefcounted(elem_layout),
        };
    }

    /// Get bundled information about a struct layout (unified for records and tuples)
    pub fn getStructInfo(self: *const Self, layout: Layout) StructInfo {
        std.debug.assert(layout.tag == .struct_);
        const struct_data = self.getStructData(layout.getStruct().idx);
        return StructInfo{
            .data = struct_data,
            .alignment = layout.getStruct().sort_key.alignment(self.targetUsize().alignment()),
            .byte_size = struct_data.size.get(self.targetUsize()),
            .fields = self.struct_fields.sliceRange(struct_data.getFields()),
            .contains_refcounted = self.layoutContainsRefcounted(layout),
        };
    }

    /// Get bundled information about a tag union layout
    pub fn getTagUnionInfo(self: *const Self, layout: Layout) TagUnionInfo {
        std.debug.assert(layout.tag == .tag_union);
        const tu_data = self.getTagUnionData(layout.getTagUnion().idx);
        return TagUnionInfo{
            .idx = layout.getTagUnion().idx,
            .data = tu_data,
            .alignment = layout.getTagUnion().sort_key.alignment(self.targetUsize().alignment()),
            .byte_size = tu_data.size.get(self.targetUsize()),
            .discriminant_offset = tu_data.discriminant_offset.get(self.targetUsize()),
            .variants = self.tag_union_variants.sliceRange(tu_data.getVariants()),
            .contains_refcounted = self.layoutContainsRefcounted(layout),
        };
    }

    /// Get the canonical discriminant offset for a tag union, for the store's target.
    pub fn getTagUnionDiscriminantOffset(self: *const Self, tu_idx: TagUnionIdx) u32 {
        return self.getTagUnionDiscriminantOffsetAt(tu_idx, self.targetUsize());
    }

    /// Get the canonical discriminant offset for a tag union at an explicit pointer width.
    pub fn getTagUnionDiscriminantOffsetAt(self: *const Self, tu_idx: TagUnionIdx, target_usize: target.TargetUsize) u32 {
        return self.getTagUnionData(tu_idx).discriminant_offset.get(target_usize);
    }

    /// Get the committed discriminant size for a tag union.
    pub fn getTagUnionDiscriminantSize(self: *const Self, tu_idx: TagUnionIdx) u8 {
        return self.getTagUnionData(tu_idx).discriminant_size;
    }

    /// Get the canonical size of a tag union, for the store's target.
    pub fn getTagUnionSize(self: *const Self, tu_idx: TagUnionIdx) u32 {
        return self.getTagUnionSizeAt(tu_idx, self.targetUsize());
    }

    /// Get the canonical size of a tag union at an explicit pointer width.
    pub fn getTagUnionSizeAt(self: *const Self, tu_idx: TagUnionIdx, target_usize: target.TargetUsize) u32 {
        return self.getTagUnionData(tu_idx).size.get(target_usize);
    }

    /// Get the canonical size of a struct, for the store's target.
    pub fn getStructSize(self: *const Self, struct_idx: StructIdx) u32 {
        return self.getStructSizeAt(struct_idx, self.targetUsize());
    }

    /// Get the canonical size of a struct at an explicit pointer width.
    pub fn getStructSizeAt(self: *const Self, struct_idx: StructIdx, target_usize: target.TargetUsize) u32 {
        return self.getStructData(struct_idx).size.get(target_usize);
    }

    /// Record a newly committed struct's field offsets for both pointer
    /// widths, which `measureStructFields` left for these `fields`, and its
    /// field positions ordered by original index, so field queries never
    /// re-walk the struct.
    fn appendStructFieldPlacement(self: *Self, fields: []const StructField) std.mem.Allocator.Error!void {
        std.debug.assert(self.scratch_field_offsets.items.len == fields.len);
        for (self.scratch_field_offsets.items) |field_offsets| {
            _ = try self.struct_field_offsets.append(self.allocator, field_offsets);
        }

        const order_start: usize = @intCast(self.struct_field_original_order.len());
        for (0..fields.len) |position| _ = try self.struct_field_original_order.append(self.allocator, @intCast(position));
        const order = self.struct_field_original_order.items()[order_start..];
        std.mem.sort(u32, order, fields, struct {
            fn lessThan(sorted_fields: []const StructField, a: u32, b: u32) bool {
                return sorted_fields[a].index < sorted_fields[b].index;
            }
        }.lessThan);

        // A field's first slot is its semantic index plus the extra slots of
        // the expanded fields before it, so one pass in semantic order
        // numbers them all.
        const slots_start: usize = @intCast(self.struct_field_ownership_slots.len());
        for (0..fields.len) |_| _ = try self.struct_field_ownership_slots.append(self.allocator, 0);
        const slots = self.struct_field_ownership_slots.items()[slots_start..];
        var extra: u32 = 0;
        for (order) |position| {
            const field = fields[position];
            slots[position] = field.index + extra;
            if (!field.is_padding) extra += self.ownershipSlotCount(field.layout) - 1;
        }
    }

    pub inline fn getStructField(self: *const Self, struct_idx: StructIdx, field_index_in_sorted_fields: u32) StructField {
        const fields = self.getStructData(struct_idx).getFields();
        std.debug.assert(field_index_in_sorted_fields < fields.count);
        const absolute_index: StructField.SafeMultiList.Idx = @fromBackingInt(@intCast(@backingInt(fields.start) + field_index_in_sorted_fields));
        return .{
            .index = self.struct_fields.fieldItem(.index, absolute_index),
            .layout = self.struct_fields.fieldItem(.layout, absolute_index),
            .is_padding = self.struct_fields.fieldItem(.is_padding, absolute_index),
        };
    }

    pub fn getStructFieldOffsetAt(
        self: *const Self,
        struct_idx: StructIdx,
        field_index_in_sorted_fields: u32,
        target_usize: target.TargetUsize,
    ) u32 {
        const fields = self.getStructData(struct_idx).getFields();
        std.debug.assert(field_index_in_sorted_fields < fields.count);
        const absolute_index: u32 = @backingInt(fields.start) + field_index_in_sorted_fields;
        return self.struct_field_offsets.items()[absolute_index].get(target_usize);
    }

    pub fn getStructFieldOffset(self: *const Self, struct_idx: StructIdx, field_index_in_sorted_fields: u32) u32 {
        return self.getStructFieldOffsetAt(struct_idx, field_index_in_sorted_fields, self.targetUsize());
    }

    /// Get the size of a struct field at the given sorted index.
    pub fn getStructFieldSize(self: *const Self, struct_idx: StructIdx, field_index_in_sorted_fields: u32) u32 {
        return self.getStructFieldSizeAt(struct_idx, field_index_in_sorted_fields, self.targetUsize());
    }

    /// Get the size of a struct field at the given sorted index for an explicit pointer width.
    pub fn getStructFieldSizeAt(self: *const Self, struct_idx: StructIdx, field_index_in_sorted_fields: u32, target_usize: target.TargetUsize) u32 {
        const field = self.getStructField(struct_idx, field_index_in_sorted_fields);
        const field_layout = self.getLayout(field.layout);
        return self.layoutSizeAlignAt(field_layout, target_usize).size;
    }

    /// Get the layout index of a struct field at the given sorted index.
    pub fn getStructFieldLayout(self: *const Self, struct_idx: StructIdx, field_index_in_sorted_fields: u32) Idx {
        return self.getStructField(struct_idx, field_index_in_sorted_fields).layout;
    }

    /// Whether the struct field at the given sorted index is an unnamed padding
    /// spacer (reserves bytes but holds no live value). Such fields must be
    /// skipped by every semantic field operation (equality, refcount, inspect,
    /// glue, construction).
    pub fn getStructFieldIsPadding(self: *const Self, struct_idx: StructIdx, field_index_in_sorted_fields: u32) bool {
        return self.getStructField(struct_idx, field_index_in_sorted_fields).is_padding;
    }

    /// Position in committed struct field order for an original field index.
    fn getStructFieldPositionByOriginalIndex(self: *const Self, struct_idx: StructIdx, original_index: u32) u32 {
        // The struct's positions ordered by original index, searched by
        // binary search.
        const fields = self.getStructData(struct_idx).getFields();
        const start: usize = @backingInt(fields.start);
        const order = self.struct_field_original_order.items()[start .. start + fields.count];
        var low: usize = 0;
        var high: usize = order.len;
        while (low < high) {
            const mid = low + (high - low) / 2;
            const position = order[mid];
            const index = self.getStructField(struct_idx, position).index;
            if (index == original_index) return position;
            if (index < original_index) {
                low = mid + 1;
            } else {
                high = mid;
            }
        }

        base.invariant(
            "layout.Store invariant violated: struct field original index {d} not found in struct {d}",
            .{ original_index, struct_idx.int_idx },
        );
    }

    /// Get the offset of a struct field by its ORIGINAL index for a target width.
    /// The original index is assigned by LIR lowering and stored on `StructField`.
    pub fn getStructFieldOffsetByOriginalIndexAt(
        self: *const Self,
        struct_idx: StructIdx,
        original_index: u32,
        target_usize: target.TargetUsize,
    ) u32 {
        const pos = self.getStructFieldPositionByOriginalIndex(struct_idx, original_index);
        return self.getStructFieldOffsetAt(struct_idx, pos, target_usize);
    }

    /// Get the offset of a struct field by its ORIGINAL index for the store target.
    pub fn getStructFieldOffsetByOriginalIndex(self: *const Self, struct_idx: StructIdx, original_index: u32) u32 {
        return self.getStructFieldOffsetByOriginalIndexAt(struct_idx, original_index, self.targetUsize());
    }

    /// Get the layout index of a struct field by its ORIGINAL index (source order).
    pub fn getStructFieldLayoutByOriginalIndex(self: *const Self, struct_idx: StructIdx, original_index: u32) Idx {
        const pos = self.getStructFieldPositionByOriginalIndex(struct_idx, original_index);
        return self.getStructField(struct_idx, pos).layout;
    }

    /// Get the size of a struct field by its ORIGINAL index for a target width.
    pub fn getStructFieldSizeByOriginalIndexAt(
        self: *const Self,
        struct_idx: StructIdx,
        original_index: u32,
        target_usize: target.TargetUsize,
    ) u32 {
        const pos = self.getStructFieldPositionByOriginalIndex(struct_idx, original_index);
        const field = self.getStructField(struct_idx, pos);
        const field_layout = self.getLayout(field.layout);
        return self.sizeAt(field_layout, target_usize);
    }

    /// Get the size of a struct field by its ORIGINAL index for the store target.
    pub fn getStructFieldSizeByOriginalIndex(self: *const Self, struct_idx: StructIdx, original_index: u32) u32 {
        return self.getStructFieldSizeByOriginalIndexAt(struct_idx, original_index, self.targetUsize());
    }

    pub fn targetUsize(self: *const Self) target.TargetUsize {
        return self.target_usize;
    }

    /// The zero-sized type layout, which every store holds at a fixed index.
    pub fn ensureZstLayout(self: *Self) Allocator.Error!Idx {
        // The store is created holding the zero-sized layout at its fixed index.
        std.debug.assert(self.getLayout(.zst).tag == .zst);
        return .zst;
    }

    /// The layout every `.boxy` dynamic local has (see `Layout.dynamic`).
    pub fn dynamicLayout(self: *Self) Allocator.Error!Idx {
        return self.insertLayout(Layout.dynamic());
    }

    /// Get both the size and alignment of a layout in a single call.
    /// This is more efficient than calling layoutSize and alignment separately
    /// since both values often share computation paths.
    pub fn layoutSizeAlign(self: *const Self, layout: Layout) SizeAlign {
        return self.layoutSizeAlignAt(layout, self.targetUsize());
    }

    /// Get both the size and alignment of a layout at an explicit pointer width.
    pub fn layoutSizeAlignAt(self: *const Self, layout: Layout, target_usize: target.TargetUsize) SizeAlign {
        return .{
            .size = @intCast(self.sizeAt(layout, target_usize)),
            .alignment = layout_mod.RocAlignment.fromByteUnits(@intCast(layout.alignment(target_usize).toByteUnits())),
        };
    }

    /// Whether a list of `in_idx` items and a list of `out_idx` items can
    /// share one allocation at `target_usize`: the same item stride, the same
    /// allocation alignment class, and the same refcounted-items header
    /// shape. A list of zero-sized items has no allocation to share.
    pub fn listItemsInterchangeableAt(self: *const Self, in_idx: Idx, out_idx: Idx, target_usize: target.TargetUsize) bool {
        const in_item = self.getLayout(in_idx);
        const in_size = self.sizeAt(in_item, target_usize);
        if (in_size == 0) return false;
        const out_item = self.getLayout(out_idx);
        if (self.sizeAt(out_item, target_usize) != in_size) return false;
        // The allocation's hidden header and the alignment passed to the
        // allocator both derive from max(ptr_width, item alignment) and from
        // whether items are refcounted (which reserves an extra item-count
        // slot for seamless slices). Both must agree or a later free would
        // compute the wrong allocation pointer.
        const ptr_width = target_usize.size();
        const in_alignment: u32 = @intCast(in_item.alignment(target_usize).toByteUnits());
        const out_alignment: u32 = @intCast(out_item.alignment(target_usize).toByteUnits());
        if (@max(ptr_width, in_alignment) != @max(ptr_width, out_alignment)) return false;
        return self.layoutContainsRefcounted(in_item) == self.layoutContainsRefcounted(out_item);
    }

    /// Whether a list's item layout occupies at most `bound` bytes, decided
    /// per pointer width. A list of zero-sized items always fits.
    pub fn listItemSizeAtMost(self: *const Self, list_layout_idx: Idx, bound: u128) layout_mod.WidthValues(bool) {
        const list_layout = self.getLayout(list_layout_idx);
        if (list_layout.tag == .list_of_zst) return layout_mod.WidthValues(bool).both(true, true);
        if (list_layout.tag != .list) base.invariant("layout.Store invariant violated: listItemSizeAtMost expects a list layout, got {s}", .{@tagName(list_layout.tag)});
        const elem = self.getLayout(self.runtimeRepresentationLayoutIdx(list_layout.getIdx()));
        return layout_mod.WidthValues(bool).both(self.sizeAt(elem, .u32) <= bound, self.sizeAt(elem, .u64) <= bound);
    }

    /// Size in bytes of a layout for a specific target. Aggregates read their
    /// precomputed per-target size; pointers/strings/lists scale with the target's
    /// pointer width. Recursion terminates at boxes.
    pub fn sizeAt(self: *const Self, layout: Layout, target_usize: target.TargetUsize) u32 {
        return switch (layout.tag) {
            .scalar => switch (layout.getScalar().tag) {
                .int => @intCast(layout.getScalar().getInt().size()),
                .frac => @intCast(layout.getScalar().getFrac().size()),
                .str => builtins.str.RocStr.word_count * target_usize.size(),
                .opaque_ptr => target_usize.size(),
                .vector => 16,
            },
            // A dynamic local holds the address of its bytes.
            .box, .box_of_zst, .erased_callable, .ptr, .dynamic => target_usize.size(),
            .list, .list_of_zst => builtins.list.RocList.word_count * target_usize.size(),
            .struct_ => self.getStructData(layout.getStruct().idx).size.get(target_usize),
            // A closure's captures follow its header, aligned; captures
            // that are themselves a closure nest the same way.
            .closure => blk: {
                var offset: u32 = 0;
                var current = layout;
                while (current.tag == .closure) {
                    const header_size: u32 = @sizeOf(layout_mod.Closure);
                    const captures_layout = self.getLayout(current.getClosure().captures_layout_idx);
                    const cap_align: u32 = @intCast(captures_layout.alignment(target_usize).toByteUnits());
                    offset += @intCast(std.mem.alignForward(u32, header_size, cap_align));
                    current = captures_layout;
                }
                break :blk offset + self.sizeAt(current, target_usize);
            },
            .tag_union => self.getTagUnionData(layout.getTagUnion().idx).size.get(target_usize),
            .zst, .hole => 0,
        };
    }

    /// A struct's total byte size for both pointer widths, laid out in field
    /// order with C-style padding, and its alignment class (the max sort key
    /// of its non-padding fields).
    const StructMetrics = struct {
        sizes: layout_mod.WidthValues(u32),
        sort_key: layout_mod.SortKey,
    };

    /// Measure the struct of `fields` in one walk, reading each field's
    /// layout once. Each field's offsets for both pointer widths (matching
    /// `getStructFieldOffset`) are left in `scratch_field_offsets`.
    fn measureStructFields(self: *Self, fields: []const StructField) std.mem.Allocator.Error!StructMetrics {
        const offsets = &self.scratch_field_offsets;
        offsets.clearRetainingCapacity();
        try offsets.ensureTotalCapacity(self.allocator, fields.len);
        var measures: [2]layout_shape.StructMeasure = .{ .{}, .{} };
        for (fields) |field| {
            const field_layout = self.getLayout(field.layout);
            const sort_key = field_layout.sortKey();
            var field_offsets: layout_mod.WidthValues(u32) = undefined;
            inline for (.{ target.TargetUsize.u32, target.TargetUsize.u64 }) |target_usize| {
                const width = @backingInt(target_usize);
                const size_align = self.layoutSizeAlignAt(field_layout, target_usize);
                field_offsets.per_target[width] = measures[width].place(.{
                    .size = size_align.size,
                    .alignment = @intCast(size_align.alignment.toByteUnits()),
                    .sort_key = sort_key,
                    .is_padding = field.is_padding,
                });
            }
            offsets.appendAssumeCapacity(field_offsets);
        }
        const m32 = measures[@backingInt(target.TargetUsize.u32)].finish();
        const m64 = measures[@backingInt(target.TargetUsize.u64)].finish();
        return .{
            .sizes = layout_mod.WidthValues(u32).both(m32.size, m64.size),
            .sort_key = m64.sort_key,
        };
    }

    /// A tag union's total size and discriminant offset for one target.
    const TagUnionMetrics = struct { size: u32, discriminant_offset: u32 };
    fn tagUnionMetricsAt(self: *const Self, variant_layouts: []const Idx, discriminant_size: u8, target_usize: target.TargetUsize) TagUnionMetrics {
        var measure = layout_shape.TagUnionMeasure.init(discriminant_size);
        for (variant_layouts) |variant_idx| {
            const variant_layout = self.getLayout(variant_idx);
            measure.addPayload(.{
                .size = self.sizeAt(variant_layout, target_usize),
                .alignment = @intCast(variant_layout.alignment(target_usize).toByteUnits()),
                .sort_key = variant_layout.sortKey(),
            });
        }
        const metrics = measure.finish();
        return .{ .size = metrics.size, .discriminant_offset = metrics.discriminant_offset };
    }

    /// Get the size in bytes of a layout, given the store's target usize.
    pub fn layoutSize(self: *const Self, layout: Layout) u32 {
        return self.layoutSizeAlign(layout).size;
    }

    /// The alignment class of a tag union from its variant payloads and
    /// discriminant size. Used at commit time.
    fn tagUnionVariantsSortKey(self: *const Self, variant_layouts: []const Idx, discriminant_size: u8) layout_mod.SortKey {
        var key = layout_shape.discriminantSortKey(discriminant_size);
        for (variant_layouts) |variant_idx| {
            key = key.max(self.getLayout(variant_idx).sortKey());
        }
        return key;
    }

    /// Check if a layout is zero-sized
    /// This simply checks if the layout has size 0
    pub fn isZeroSized(self: *const Self, l: Layout) bool {
        // A hole occupies no bytes, but a list or box of holes is an ordinary
        // list or box whose items no code reads, not a list of zero-sized items.
        return l.tag != .hole and self.layoutSize(l) == 0;
    }

    /// Check if a layout contains any refcounted data (directly or transitively).
    /// This is more comprehensive than Layout.isRefcounted() which only checks if
    /// the layout itself is heap-allocated. This function also returns true for
    /// tuples/records that contain strings, lists, or heap-allocated boxes.
    ///
    /// For struct/tag-union layouts the answer is read from a bit precomputed when
    /// the layout was committed (`StructData.contains_refcounted`), so this is O(1)
    /// and never allocates. Closures defer to their captures layout (a bounded
    /// chain). Recursion is not a concern: recursive back-edges are materialized as
    /// box layouts, which short-circuit to `true` here. `box_of_zst` is the
    /// exception: it has pointer-sized runtime representation, but uses the
    /// null pointer and has no refcount header.
    pub fn layoutContainsRefcounted(self: *const Self, l: Layout) bool {
        return switch (l.tag) {
            .scalar => l.getScalar().tag == .str,
            .list, .list_of_zst, .box, .erased_callable => true,
            // Compiler-internal pointers are never refcounted (TRMC holes); this is
            // what keeps ARC from tracking hole/head locals.
            .ptr, .box_of_zst => false,
            .zst => false,
            // A hole stands for an element no procedure body touches.
            .hole => false,
            // A dynamic local is one opaque owned unit: its descriptor decides
            // at runtime whether anything in it is refcounted.
            .dynamic => true,
            .struct_ => self.getStructData(l.getStruct().idx).contains_refcounted,
            .tag_union => self.getTagUnionData(l.getTagUnion().idx).contains_refcounted,
            .closure => blk: {
                var captures = self.getLayout(l.getClosure().captures_layout_idx);
                while (captures.tag == .closure) captures = self.getLayout(captures.getClosure().captures_layout_idx);
                break :blk self.layoutContainsRefcounted(captures);
            },
        };
    }

    /// The number of ownership slots a value of this layout occupies inside a
    /// struct. Every layout but a struct holding refcounted data is one slot,
    /// padding spacers included. A struct holding refcounted data numbers its
    /// fields' slots by semantic index, a refcounted struct field expanding
    /// into its own slots in place: a field's first slot is its semantic
    /// index plus the extra slots of the expanded fields before it. A flat
    /// struct's slots are therefore exactly its semantic field indices, and
    /// a refcounted struct nested in a field covers a contiguous slot range.
    /// ARC field takes, residual releases, and residual shells name stored
    /// units by slot. Struct counts are precomputed when the struct commits.
    pub fn ownershipSlotCount(self: *const Self, layout_idx: Idx) u32 {
        const l = self.getLayout(layout_idx);
        if (l.tag != .struct_) return 1;
        const data = self.getStructData(l.getStruct().idx);
        return if (data.contains_refcounted) data.ownership_slots else 1;
    }

    /// The first ownership slot of a struct's field, by semantic index.
    pub fn ownershipSlotBase(self: *const Self, struct_layout_idx: Idx, field_index: u32) u32 {
        const struct_idx = self.getLayout(struct_layout_idx).getStruct().idx;
        if (!self.getStructData(struct_idx).expands_fields) return field_index;
        return self.ownershipSlotBaseAt(struct_layout_idx, self.getStructFieldPositionByOriginalIndex(struct_idx, field_index));
    }

    /// The first ownership slot of a struct's field, by its position in the
    /// struct's committed field order.
    pub fn ownershipSlotBaseAt(self: *const Self, struct_layout_idx: Idx, position: u32) u32 {
        countWork(&work_counts.ownership_slot_field_reads);
        const fields = self.getStructData(self.getLayout(struct_layout_idx).getStruct().idx).getFields();
        std.debug.assert(position < fields.count);
        return self.struct_field_ownership_slots.items()[@as(usize, @backingInt(fields.start)) + position];
    }

    /// Ownership slot facts of a struct about to commit, from its already
    /// committed field layouts.
    fn computeStructOwnershipSlots(self: *const Self, fields: []const StructField, contains_refcounted: bool) struct { count: u32, expands_fields: bool } {
        if (!contains_refcounted) return .{ .count = 1, .expands_fields = false };
        var end: u32 = 0;
        var extra: u32 = 0;
        for (fields) |field| {
            end = @max(end, field.index + 1);
            if (field.is_padding) continue;
            extra += self.ownershipSlotCount(field.layout) - 1;
        }
        return .{ .count = end + extra, .expands_fields = extra != 0 };
    }

    /// One ownership slot that holds refcounted data: a slot whose layout is
    /// not a refcounted struct (those expand into their own slots).
    pub const RcSlot = struct {
        slot: u32,
        layout: Idx,
    };

    /// Append the refcounted ownership slots of a struct layout, in slot
    /// order, numbered from `slot_base`. Fields visited in semantic order
    /// cover ascending slot ranges, so the slots come out in order.
    pub fn appendRcSlots(
        self: *const Self,
        allocator: std.mem.Allocator,
        struct_layout_idx: Idx,
        slot_base: u32,
        out: *std.ArrayList(RcSlot),
    ) std.mem.Allocator.Error!void {
        const struct_idx = self.getLayout(struct_layout_idx).getStruct().idx;
        const fields = self.getStructData(struct_idx).getFields();
        const start: usize = @backingInt(fields.start);
        for (self.struct_field_original_order.items()[start .. start + fields.count]) |position| {
            countWork(&work_counts.ownership_slot_field_reads);
            const field = self.getStructField(struct_idx, position);
            if (field.is_padding) continue;
            const field_layout = self.getLayout(field.layout);
            if (!self.layoutContainsRefcounted(field_layout)) continue;
            const field_base = slot_base + self.ownershipSlotBaseAt(struct_layout_idx, position);
            if (field_layout.tag == .struct_) {
                try self.appendRcSlots(allocator, field.layout, field_base, out);
            } else {
                try out.append(allocator, .{ .slot = field_base, .layout = field.layout });
            }
        }
    }

    /// Compute whether a struct contains refcounted data from its already-committed
    /// field layouts. Used to populate `StructData.contains_refcounted` at commit time.
    fn computeStructContainsRefcounted(self: *const Self, fields: []const StructField) bool {
        for (fields) |field| {
            // Padding spacers hold uninitialized bytes, never a live value, so
            // they are never refcounted even when their size came from a
            // refcounted type.
            if (field.is_padding) continue;
            if (self.layoutContainsRefcounted(self.getLayout(field.layout))) return true;
        }
        return false;
    }

    /// Compute whether a tag union contains refcounted data from its already-committed
    /// variant payload layouts. Used to populate `TagUnionData.contains_refcounted`.
    fn computeTagUnionContainsRefcounted(self: *const Self, variant_layouts: []const Idx) bool {
        for (variant_layouts) |variant_layout_idx| {
            if (self.layoutContainsRefcounted(self.getLayout(variant_layout_idx))) return true;
        }
        return false;
    }

    pub fn rcHelperPlan(self: *const Self, helper_key: @import("./rc_helper.zig").HelperKey) @import("./rc_helper.zig").Plan {
        return rc_helper.Resolver.init(self).plan(helper_key);
    }

    pub fn rcHelperStructFieldCount(self: *const Self, struct_plan: @import("./rc_helper.zig").StructPlan) u32 {
        return rc_helper.Resolver.init(self).structFieldCount(struct_plan);
    }

    pub fn rcHelperStructFieldPlan(self: *const Self, struct_plan: @import("./rc_helper.zig").StructPlan, field_index: u32) ?@import("./rc_helper.zig").FieldPlan {
        return rc_helper.Resolver.init(self).structFieldPlan(struct_plan, field_index);
    }

    pub fn rcHelperTagUnionVariantCount(self: *const Self, tag_plan: @import("./rc_helper.zig").TagUnionPlan) u32 {
        return rc_helper.Resolver.init(self).tagUnionVariantCount(tag_plan);
    }

    pub fn rcHelperTagUnionDiscriminantOffset(self: *const Self, tag_plan: @import("./rc_helper.zig").TagUnionPlan) u32 {
        return rc_helper.Resolver.init(self).tagUnionDiscriminantOffset(tag_plan);
    }

    pub fn rcHelperTagUnionDiscriminantSize(self: *const Self, tag_plan: @import("./rc_helper.zig").TagUnionPlan) u8 {
        return rc_helper.Resolver.init(self).tagUnionDiscriminantSize(tag_plan);
    }

    pub fn rcHelperTagUnionTotalSize(self: *const Self, tag_plan: @import("./rc_helper.zig").TagUnionPlan) u32 {
        return rc_helper.Resolver.init(self).tagUnionTotalSize(tag_plan);
    }

    pub fn rcHelperTagUnionVariantPlan(self: *const Self, tag_plan: @import("./rc_helper.zig").TagUnionPlan, variant_index: u32) ?@import("./rc_helper.zig").HelperKey {
        return rc_helper.Resolver.init(self).tagUnionVariantPlan(tag_plan, variant_index);
    }

    pub fn insertLayout(self: *Self, layout: Layout) std.mem.Allocator.Error!Idx {
        const trace = tracy.traceNamed(@src(), "layoutStore.insertLayout");
        defer trace.end();

        if (layout.tag == .scalar) return idxFromScalar(layout.getScalar());
        if (layout.tag == .zst) return .zst;

        try self.buildExistingLayoutInternKey(layout);
        if (self.lookupInternedScratchKey()) |existing| return existing;

        const result = try self.reserveLayout(layout);
        try self.rememberScratchInternKey(result);
        return result;
    }

    /// Update an existing layout at the given index.
    /// Used for recursive types where we reserve a slot first and fill it in later.
    pub fn updateLayout(self: *Self, idx: Idx, layout: Layout) void {
        const ptr = self.layouts.get(@fromBackingInt(@intCast(@backingInt(idx))));
        ptr.* = layout;
        self.digest_cache.invalidateLayout(idx);
        self.resolved_list_layouts.items()[@backingInt(idx)] = .of(self.computeResolvedListLayoutIdx(idx));
        self.layout_facts.items()[@backingInt(idx)].holds_hole = self.reachesHole(idx);
    }

    /// Overwrite a layout that the running graph commit reserved. The commit
    /// resolves list layouts once its layouts are finished.
    fn setCommitLayout(self: *Self, idx: Idx, layout: Layout) void {
        self.layouts.get(@fromBackingInt(@intCast(@backingInt(idx)))).* = layout;
        self.digest_cache.invalidateLayout(idx);
    }

    fn computeResolvedListLayoutIdx(self: *const Self, start: Idx) ?Idx {
        var current = start;
        var steps: usize = 0;
        while (steps < self.layouts.len()) : (steps += 1) {
            const layout = self.getLayout(current);
            if (layout.tag == .list or layout.tag == .list_of_zst) return current;
            if (layout.tag == .box) {
                current = layout.getIdx();
                continue;
            }
            return null;
        }
        base.invariant(
            "layout.Store invariant violated: list-layout resolution encountered a cycle starting at layout {d}",
            .{@backingInt(start)},
        );
    }

    pub fn resolvedListLayoutIdx(self: *const Self, layout_idx: Idx) ?Idx {
        return self.resolved_list_layouts.items()[@backingInt(layout_idx)].get();
    }
};

fn askListItemSizeOfScalar() std.mem.Allocator.Error!void {
    var store = try Store.init(std.testing.allocator, .u64);
    defer store.deinit();
    _ = store.listItemSizeAtMost(.u8, 8);
}

// In builds without runtime safety the invariant is the same `unreachable`
// the site states, so release codegen of `listItemSizeAtMost` is unchanged.
test "listItemSizeAtMost reports a non-list layout as a violated invariant" {
    try base.death_test.expectPanic(
        "layout.Store invariant violated: listItemSizeAtMost expects a list layout, got scalar",
        askListItemSizeOfScalar,
        .{},
    );
}

test "layout store commits struct fields in canonical structural order" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const semantic_fields = [_]StructField{
        .{ .index = 0, .layout = .u8 },
        .{ .index = 1, .layout = .u64 },
        .{ .index = 2, .layout = .u16 },
        .{ .index = 3, .layout = .bool },
        .{ .index = 4, .layout = .u8 },
    };

    const layout_idx = try store.putStructFields(&semantic_fields);
    const layout_val = store.getLayout(layout_idx);
    try testing.expectEqual(LayoutTag.struct_, layout_val.tag);

    const struct_idx = layout_val.getStruct().idx;
    const committed = store.struct_fields.sliceRange(store.getStructData(struct_idx).getFields());
    try testing.expectEqual(@as(usize, 5), committed.len);

    const expected_indices = [_]u16{ 1, 2, 0, 3, 4 };
    for (expected_indices, 0..) |expected_index, i| {
        try testing.expectEqual(expected_index, committed.get(@intCast(i)).index);
    }

    try testing.expectEqual(@as(u32, 0), store.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
    try testing.expectEqual(@as(u32, 8), store.getStructFieldOffsetByOriginalIndex(struct_idx, 2));
    try testing.expectEqual(@as(u32, 10), store.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try testing.expectEqual(@as(u32, 11), store.getStructFieldOffsetByOriginalIndex(struct_idx, 3));
    try testing.expectEqual(@as(u32, 12), store.getStructFieldOffsetByOriginalIndex(struct_idx, 4));
    try testing.expectEqual(@as(u32, 16), store.getStructSize(struct_idx));
}

test "putNominalStructFields keeps a padding-free declared order verbatim" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // Declared order { _:U8, _:U8, _:U8, _:U8, x:U32 }—mirrors a C struct
    // with three padding bytes before a u32. Alignment sort would hoist the u32
    // first; declared order must be kept.
    const declared_fields = [_]StructField{
        .{ .index = 0, .layout = .u8 },
        .{ .index = 1, .layout = .u8 },
        .{ .index = 2, .layout = .u8 },
        .{ .index = 3, .layout = .u8 },
        .{ .index = 4, .layout = .u32 },
    };

    const layout_idx = try store.putNominalStructFields(&declared_fields);
    const struct_idx = store.getLayout(layout_idx).getStruct().idx;

    const committed = store.struct_fields.sliceRange(store.getStructData(struct_idx).getFields());
    const expected_indices = [_]u16{ 0, 1, 2, 3, 4 };
    for (expected_indices, 0..) |expected_index, i| {
        try testing.expectEqual(expected_index, committed.get(@intCast(i)).index);
    }
    try testing.expectEqual(@as(u32, 4), store.getStructFieldOffsetByOriginalIndex(struct_idx, 4));
    try testing.expectEqual(@as(u32, 8), store.getStructSize(struct_idx));
}

test "putNominalStructFields keeps declared order and inserts C-style padding" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // Declared { a:U32, b:U8, c:U16 } stays in declared order; c is 2-byte aligned,
    // so a byte of padding sits between b and c: a@0, b@4, c@6.
    const declared_fields = [_]StructField{
        .{ .index = 0, .layout = .u32 },
        .{ .index = 1, .layout = .u8 },
        .{ .index = 2, .layout = .u16 },
    };

    const layout_idx = try store.putNominalStructFields(&declared_fields);
    const struct_idx = store.getLayout(layout_idx).getStruct().idx;

    try testing.expectEqual(@as(u32, 0), store.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try testing.expectEqual(@as(u32, 4), store.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
    try testing.expectEqual(@as(u32, 6), store.getStructFieldOffsetByOriginalIndex(struct_idx, 2));
    try testing.expectEqual(@as(u32, 8), store.getStructSize(struct_idx));
}

test "commitGraph interns an acyclic graph without placeholder layouts" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // `{ names : List(Str), count : U64 }`
    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);
    const struct_node = try graph.reserveNode(testing.allocator);
    const list_node = try graph.reserveNode(testing.allocator);
    graph.setNode(list_node, .{ .list = .{ .canonical = .str } });
    graph.setNode(struct_node, .{ .struct_ = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = list_node } },
        .{ .index = 1, .child = .{ .canonical = .u64 } },
    }) });

    const layouts_before = store.layoutCount();
    const struct_rows_before = store.struct_data.len();
    var commit = try store.commitGraph(&graph, .{ .local = struct_node });
    defer commit.deinit(testing.allocator);

    // Exactly the list and the struct are added, each once.
    try testing.expectEqual(layouts_before + 2, store.layoutCount());
    try testing.expectEqual(struct_rows_before + 1, store.struct_data.len());
    try testing.expectEqual(try store.insertList(.str), commit.value_layouts[@backingInt(list_node)]);
    try testing.expectEqual(commit.root_idx, try store.putStructFields(&[_]StructField{
        .{ .index = 0, .layout = commit.value_layouts[@backingInt(list_node)] },
        .{ .index = 1, .layout = .u64 },
    }));
    try testing.expectEqual(layouts_before + 2, store.layoutCount());
}

test "commitGraph keeps a nominal struct with a `_` field in declared order" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);

    const struct_node = try graph.reserveNode(testing.allocator);
    // Declared order { a:U8, b:U8, c:U8, d:U8, e:U32 } plus an unnamed `_ : {}`
    // marker (a zero-sized padding field). The marker opts the struct into
    // declared-order layout; without it the struct sorts structurally and hoists
    // the u32 to offset 0.
    const fields = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .canonical = .u8 } },
        .{ .index = 1, .child = .{ .canonical = .u8 } },
        .{ .index = 2, .child = .{ .canonical = .u8 } },
        .{ .index = 3, .child = .{ .canonical = .u8 } },
        .{ .index = 4, .child = .{ .canonical = .u32 } },
        .{ .index = 5, .child = .{ .canonical = .zst }, .is_padding = true },
    });
    graph.setNode(struct_node, .{ .struct_ = graph.declaredOrder(fields) });

    var commit = try store.commitGraph(&graph, .{ .local = struct_node });
    defer commit.deinit(testing.allocator);

    const struct_idx = store.getLayout(commit.root_idx).getStruct().idx;
    // Declared order keeps the u32 at offset 4, not 0.
    try testing.expectEqual(@as(u32, 0), store.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try testing.expectEqual(@as(u32, 4), store.getStructFieldOffsetByOriginalIndex(struct_idx, 4));
    try testing.expectEqual(@as(u32, 8), store.getStructSize(struct_idx));
}

test "commitGraph structural order ignores graph field presentation order" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);

    const struct_node = try graph.reserveNode(testing.allocator);
    // The graph presents two equal-key fields in reverse semantic order. A
    // structural commit must use their canonical indices, never input order.
    const fields = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 1, .child = .{ .canonical = .f32 } },
        .{ .index = 0, .child = .{ .canonical = .f32 } },
    });
    graph.setNode(struct_node, .{ .struct_ = fields });

    var commit = try store.commitGraph(&graph, .{ .local = struct_node });
    defer commit.deinit(testing.allocator);

    const struct_idx = store.getLayout(commit.root_idx).getStruct().idx;
    try testing.expectEqual(@as(u32, 0), store.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try testing.expectEqual(@as(u32, 4), store.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
    try testing.expectEqual(@as(u32, 8), store.getStructSize(struct_idx));
}

test "uninterned struct layouts use the same structural order as interned ones" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const semantic_fields = [_]StructField{
        .{ .index = 0, .layout = .u8 },
        .{ .index = 1, .layout = .u64 },
        .{ .index = 2, .layout = .u16 },
        .{ .index = 3, .layout = .bool },
        .{ .index = 4, .layout = .u8 },
    };

    const interned_idx = try store.putStructFields(&semantic_fields);
    const interned_layout = store.getLayout(interned_idx);
    const uninterned_layout = try store.buildUninternedStructLayout(&semantic_fields, .structural);

    try testing.expectEqual(LayoutTag.struct_, interned_layout.tag);
    try testing.expectEqual(LayoutTag.struct_, uninterned_layout.tag);
    try testing.expectEqual(interned_layout.getStruct().sort_key, uninterned_layout.getStruct().sort_key);

    const interned_struct = store.getStructData(interned_layout.getStruct().idx);
    const uninterned_struct = store.getStructData(uninterned_layout.getStruct().idx);
    try testing.expectEqual(interned_struct.size, uninterned_struct.size);

    const interned_fields = store.struct_fields.sliceRange(interned_struct.getFields());
    const uninterned_fields = store.struct_fields.sliceRange(uninterned_struct.getFields());
    try testing.expectEqual(interned_fields.len, uninterned_fields.len);

    for (0..interned_fields.len) |i| {
        const left = interned_fields.get(@intCast(i));
        const right = uninterned_fields.get(@intCast(i));
        try testing.expectEqual(left.index, right.index);
        try testing.expectEqual(left.layout, right.layout);
    }
}

test "uninterned struct layouts preserve explicit declared order" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const declared_fields = [_]StructField{
        .{ .index = 0, .layout = .u8 },
        .{ .index = 2, .layout = .zst, .is_padding = true },
        .{ .index = 1, .layout = .u64 },
    };
    const uninterned_layout = try store.buildUninternedStructLayout(&declared_fields, .declared);
    const struct_idx = uninterned_layout.getStruct().idx;

    try testing.expectEqual(@as(u32, 0), store.getStructFieldOffsetByOriginalIndex(struct_idx, 0));
    try testing.expectEqual(@as(u32, 8), store.getStructFieldOffsetByOriginalIndex(struct_idx, 1));
    try testing.expectEqual(@as(u32, 16), store.getStructSize(struct_idx));
}

test "layout store records explicit resolved list layout facts for boxed lists" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const list_idx = try store.insertLayout(Layout.list(.u8));
    const boxed_list_idx = try store.insertLayout(Layout.box(list_idx));
    const boxed_boxed_list_idx = try store.insertLayout(Layout.box(boxed_list_idx));
    const boxed_scalar_idx = try store.insertLayout(Layout.box(.u8));

    try testing.expectEqual(list_idx, store.resolvedListLayoutIdx(list_idx).?);
    try testing.expectEqual(list_idx, store.resolvedListLayoutIdx(boxed_list_idx).?);
    try testing.expectEqual(list_idx, store.resolvedListLayoutIdx(boxed_boxed_list_idx).?);
    try testing.expectEqual(@as(?Idx, null), store.resolvedListLayoutIdx(boxed_scalar_idx));
    try testing.expectEqual(@as(?Idx, null), store.resolvedListLayoutIdx(.u8));
}

test "ZST containers have distinct RC semantics" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const list_zst_idx = try store.insertLayout(Layout.listOfZst());
    const box_zst_idx = try store.insertLayout(Layout.boxOfZst());

    try testing.expect(!store.layoutContainsRefcounted(store.getLayout(.zst)));
    try testing.expect(store.layoutContainsRefcounted(store.getLayout(list_zst_idx)));
    try testing.expect(!store.layoutContainsRefcounted(store.getLayout(box_zst_idx)));

    const list_abi = store.builtinListAbi(list_zst_idx);
    try testing.expectEqual(@as(?Idx, null), list_abi.elem_layout_idx);
    try testing.expectEqual(@as(u32, 0), list_abi.elem_size);
    try testing.expect(!list_abi.contains_refcounted);

    const box_abi = store.builtinBoxAbi(box_zst_idx);
    try testing.expectEqual(@as(?Idx, null), box_abi.elem_layout_idx);
    try testing.expectEqual(@as(u32, 0), box_abi.elem_size);
    try testing.expect(!box_abi.contains_refcounted);

    try testing.expectEqual(
        rc_helper.Plan.noop,
        store.rcHelperPlan(.{ .op = .decref, .layout_idx = box_zst_idx }),
    );
}

test "ownership slots follow semantic indices and expand nested refcounted structs" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // A flat struct's slots are its semantic indices, sparse ones included.
    const sparse_idx = try store.putStructFields(&.{
        .{ .index = 0, .layout = .i64 },
        .{ .index = 128, .layout = .str },
    });
    try testing.expectEqual(@as(u32, 128), store.ownershipSlotBase(sparse_idx, 128));
    try testing.expectEqual(@as(u32, 129), store.ownershipSlotCount(sparse_idx));

    // A struct without refcounted data stays one slot.
    const scalars_idx = try store.putStructFields(&.{
        .{ .index = 0, .layout = .i64 },
        .{ .index = 1, .layout = .i64 },
    });
    const with_scalars_idx = try store.putStructFields(&.{
        .{ .index = 0, .layout = scalars_idx },
        .{ .index = 1, .layout = .str },
    });
    try testing.expectEqual(@as(u32, 1), store.ownershipSlotBase(with_scalars_idx, 1));
    try testing.expectEqual(@as(u32, 2), store.ownershipSlotCount(with_scalars_idx));

    // inner = { 0: Str, 1: I64, 2: Str } expands in place inside
    // outer = { 0: I64, 1: inner, 2: Str }.
    const inner_idx = try store.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .i64 },
        .{ .index = 2, .layout = .str },
    });
    const outer_idx = try store.putStructFields(&.{
        .{ .index = 0, .layout = .i64 },
        .{ .index = 1, .layout = inner_idx },
        .{ .index = 2, .layout = .str },
    });
    try testing.expectEqual(@as(u32, 0), store.ownershipSlotBase(outer_idx, 0));
    try testing.expectEqual(@as(u32, 1), store.ownershipSlotBase(outer_idx, 1));
    try testing.expectEqual(@as(u32, 4), store.ownershipSlotBase(outer_idx, 2));
    try testing.expectEqual(@as(u32, 5), store.ownershipSlotCount(outer_idx));

    var slots = std.ArrayList(Store.RcSlot).empty;
    defer slots.deinit(testing.allocator);
    try store.appendRcSlots(testing.allocator, outer_idx, 0, &slots);
    try testing.expectEqual(@as(usize, 3), slots.items.len);
    try testing.expectEqual(Store.RcSlot{ .slot = 1, .layout = .str }, slots.items[0]);
    try testing.expectEqual(Store.RcSlot{ .slot = 3, .layout = .str }, slots.items[1]);
    try testing.expectEqual(Store.RcSlot{ .slot = 4, .layout = .str }, slots.items[2]);
}

test "RC helper plans recurse through only refcounted struct fields" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const list_str_idx = try store.insertList(.str);
    const fields = [_]StructField{
        .{ .index = 0, .layout = .u8 },
        .{ .index = 1, .layout = .str },
        .{ .index = 2, .layout = list_str_idx },
    };

    const struct_idx = try store.putStructFields(&fields);
    const plan = store.rcHelperPlan(.{ .op = .decref, .layout_idx = struct_idx });
    try testing.expectEqual(std.meta.Tag(rc_helper.Plan).struct_, std.meta.activeTag(plan));

    const struct_plan = plan.struct_;
    try testing.expectEqual(@as(u32, 3), store.rcHelperStructFieldCount(struct_plan));

    var refcounted_field_count: u32 = 0;
    var saw_str = false;
    var saw_list = false;
    for (0..store.rcHelperStructFieldCount(struct_plan)) |field_index| {
        const field_plan = store.rcHelperStructFieldPlan(struct_plan, @intCast(field_index)) orelse continue;
        refcounted_field_count += 1;
        try testing.expectEqual(rc_helper.RcOp.decref, field_plan.child.op);
        if (field_plan.child.layout_idx == .str) {
            saw_str = true;
        } else if (field_plan.child.layout_idx == list_str_idx) {
            saw_list = true;
        } else {
            return error.UnexpectedRefcountedStructField;
        }
    }

    try testing.expectEqual(@as(u32, 2), refcounted_field_count);
    try testing.expect(saw_str);
    try testing.expect(saw_list);
}

test "RC helper plans publish nested list and box child helpers" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const list_str_idx = try store.insertList(.str);
    const boxed_list_str_idx = try store.insertBox(list_str_idx);

    const list_plan = store.rcHelperPlan(.{ .op = .decref, .layout_idx = list_str_idx });
    try testing.expectEqual(std.meta.Tag(rc_helper.Plan).list_decref, std.meta.activeTag(list_plan));
    try testing.expectEqual(rc_helper.HelperKey{ .op = .decref, .layout_idx = .str }, list_plan.list_decref.child.?);

    const box_plan = store.rcHelperPlan(.{ .op = .free, .layout_idx = boxed_list_str_idx });
    try testing.expectEqual(std.meta.Tag(rc_helper.Plan).box_free, std.meta.activeTag(box_plan));
    try testing.expectEqual(rc_helper.HelperKey{ .op = .decref, .layout_idx = list_str_idx }, box_plan.box_free.child.?);
}

test "RC helper plans recurse through tag-union payload variants" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const payload_record_idx = try store.putStructFields(&[_]StructField{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .u64 },
    });
    const variants = [_]Idx{
        try store.ensureZstLayout(),
        payload_record_idx,
    };
    const tag_union_idx = try store.putTagUnion(&variants);

    const plan = store.rcHelperPlan(.{ .op = .free, .layout_idx = tag_union_idx });
    try testing.expectEqual(std.meta.Tag(rc_helper.Plan).tag_union, std.meta.activeTag(plan));

    const tag_plan = plan.tag_union;
    try testing.expectEqual(@as(u32, 2), store.rcHelperTagUnionVariantCount(tag_plan));
    try testing.expectEqual(@as(?rc_helper.HelperKey, null), store.rcHelperTagUnionVariantPlan(tag_plan, 0));
    try testing.expectEqual(
        rc_helper.HelperKey{ .op = .decref, .layout_idx = payload_record_idx },
        store.rcHelperTagUnionVariantPlan(tag_plan, 1).?,
    );
}

test "erased callable layouts use explicit erased-callable RC helper plans" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const erased_callable_idx = try store.insertErasedCallable();
    try testing.expect(store.layoutContainsRefcounted(store.getLayout(erased_callable_idx)));

    try testing.expectEqual(
        std.meta.Tag(rc_helper.Plan).erased_callable_incref,
        std.meta.activeTag(store.rcHelperPlan(.{ .op = .incref, .layout_idx = erased_callable_idx })),
    );
    try testing.expectEqual(
        std.meta.Tag(rc_helper.Plan).erased_callable_decref,
        std.meta.activeTag(store.rcHelperPlan(.{ .op = .decref, .layout_idx = erased_callable_idx })),
    );
    try testing.expectEqual(
        std.meta.Tag(rc_helper.Plan).erased_callable_free,
        std.meta.activeTag(store.rcHelperPlan(.{ .op = .free, .layout_idx = erased_callable_idx })),
    );
}

test "bool layout is an ordinary two-variant tag union with zst payloads" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const bool_layout = store.getLayout(.bool);
    try testing.expectEqual(LayoutTag.tag_union, bool_layout.tag);
    const info = store.getTagUnionInfo(bool_layout);
    try testing.expectEqual(@as(usize, 2), info.variants.len);
    try testing.expectEqual(@as(u32, 1), info.size());
    try testing.expectEqual(@as(u8, 1), info.data.discriminant_size);
    for (0..info.variants.len) |i| {
        try testing.expectEqual(Idx.zst, info.variants.get(i).payload_layout);
    }
}

test "zst layout has zst tag and size 0" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    try testing.expectEqual(LayoutTag.zst, store.getLayout(.zst).tag);
    try testing.expectEqual(@as(u32, 0), store.layoutSize(store.getLayout(.zst)));
}

test "putStructFields collapses all-zero-sized records to the zst layout" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    const idx = try store.putStructFields(&[_]StructField{
        .{ .index = 0, .layout = .zst },
        .{ .index = 1, .layout = .zst },
    });
    try testing.expectEqual(Idx.zst, idx);
}

test "putTagUnion collapses a single-variant union with zst payload to the zst layout" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    const idx = try store.putTagUnion(&[_]Idx{.zst});
    try testing.expectEqual(Idx.zst, idx);
}

test "single-tag union with non-zero-sized payload keeps tag_union layout and payload size" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    const idx = try store.putTagUnion(&[_]Idx{.u64});
    try testing.expectEqual(LayoutTag.tag_union, store.getLayout(idx).tag);
    try testing.expectEqual(@as(u32, 8), store.layoutSize(store.getLayout(idx)));
}

test "putTuple interns identical tuple shapes to the same layout idx" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();
    const a = try store.putTuple(&[_]Layout{ Layout.int(.u64), Layout.str() });
    const b = try store.putTuple(&[_]Layout{ Layout.int(.u64), Layout.str() });
    try testing.expectEqual(a, b);
}

test "putTagUnion interns identical variant payload shapes to the same layout idx" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const variants = [_]Idx{ .zst, .u64, .str };
    const a = try store.putTagUnion(&variants);
    const b = try store.putTagUnion(&variants);
    try testing.expectEqual(a, b);
    try testing.expectEqual(LayoutTag.tag_union, store.getLayout(a).tag);
}

test "commitGraph produces identical recursive tag union shapes regardless of construction order" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    var graph_a = LayoutGraph{};
    defer graph_a.deinit(testing.allocator);
    const node_a = try graph_a.reserveNode(testing.allocator);
    const box_a = try graph_a.reserveNode(testing.allocator);
    graph_a.setNode(box_a, .{ .box = .{ .local = node_a } });
    const refs_a = try graph_a.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = box_a } });
    graph_a.setNode(node_a, .{ .tag_union = refs_a });
    var commit_a = try store.commitGraph(&graph_a, .{ .local = node_a });
    defer commit_a.deinit(testing.allocator);

    var graph_b = LayoutGraph{};
    defer graph_b.deinit(testing.allocator);
    const box_b = try graph_b.reserveNode(testing.allocator);
    const node_b = try graph_b.reserveNode(testing.allocator);
    graph_b.setNode(box_b, .{ .box = .{ .local = node_b } });
    const refs_b = try graph_b.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = box_b } });
    graph_b.setNode(node_b, .{ .tag_union = refs_b });
    var commit_b = try store.commitGraph(&graph_b, .{ .local = node_b });
    defer commit_b.deinit(testing.allocator);

    try testing.expectEqual(commit_a.root_idx, commit_b.root_idx);

    var graph_c = LayoutGraph{};
    defer graph_c.deinit(testing.allocator);
    const node_c = try graph_c.reserveNode(testing.allocator);
    const box_c = try graph_c.reserveNode(testing.allocator);
    graph_c.setNode(box_c, .{ .box = .{ .local = node_c } });
    const refs_c = try graph_c.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .u8 }, .{ .local = box_c } });
    graph_c.setNode(node_c, .{ .tag_union = refs_c });
    var commit_c = try store.commitGraph(&graph_c, .{ .local = node_c });
    defer commit_c.deinit(testing.allocator);

    try testing.expect(commit_a.root_idx != commit_c.root_idx);

    var graph_d = LayoutGraph{};
    defer graph_d.deinit(testing.allocator);
    const nominal_d = try graph_d.reserveNode(testing.allocator);
    const box_d = try graph_d.reserveNode(testing.allocator);
    const node_d = try graph_d.reserveNode(testing.allocator);
    graph_d.setNode(nominal_d, .{ .nominal = .{ .local = node_d } });
    graph_d.setNode(box_d, .{ .box = .{ .local = nominal_d } });
    const refs_d = try graph_d.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = box_d } });
    graph_d.setNode(node_d, .{ .tag_union = refs_d });
    var commit_d = try store.commitGraph(&graph_d, .{ .local = node_d });
    defer commit_d.deinit(testing.allocator);

    try testing.expectEqual(commit_a.root_idx, commit_d.root_idx);

    const root_a = store.getLayout(commit_a.root_idx);
    const root_b = store.getLayout(commit_b.root_idx);
    try testing.expectEqual(LayoutTag.tag_union, root_a.tag);
    try testing.expectEqual(LayoutTag.tag_union, root_b.tag);

    const info_a = store.getTagUnionInfo(root_a);
    const info_b = store.getTagUnionInfo(root_b);
    try testing.expectEqual(info_a.variants.len, info_b.variants.len);
    for (0..info_a.variants.len) |i| {
        const a_tag = store.getLayout(info_a.variants.get(i).payload_layout).tag;
        const b_tag = store.getLayout(info_b.variants.get(i).payload_layout).tag;
        try testing.expectEqual(a_tag, b_tag);
    }
}

test "commitGraph identifies recursive nodes by reduced position, not by unrolling depth" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // `T = [Z, Box(T)]` tied directly.
    var tied = LayoutGraph{};
    defer tied.deinit(testing.allocator);
    const tied_union = try tied.reserveNode(testing.allocator);
    const tied_box = try tied.reserveNode(testing.allocator);
    tied.setNode(tied_box, .{ .box = .{ .local = tied_union } });
    tied.setNode(tied_union, .{ .tag_union = try tied.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = tied_box } }) });
    var tied_commit = try store.commitGraph(&tied, .{ .local = tied_union });
    defer tied_commit.deinit(testing.allocator);

    // The same infinite type unrolled once before the knot closes:
    // `T1 = [Z, Box(T2)]`, `T2 = [Z, Box(T1)]`.
    var unrolled = LayoutGraph{};
    defer unrolled.deinit(testing.allocator);
    const union_one = try unrolled.reserveNode(testing.allocator);
    const box_one = try unrolled.reserveNode(testing.allocator);
    const union_two = try unrolled.reserveNode(testing.allocator);
    const box_two = try unrolled.reserveNode(testing.allocator);
    unrolled.setNode(box_one, .{ .box = .{ .local = union_two } });
    unrolled.setNode(box_two, .{ .box = .{ .local = union_one } });
    unrolled.setNode(union_one, .{ .tag_union = try unrolled.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = box_one } }) });
    unrolled.setNode(union_two, .{ .tag_union = try unrolled.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = box_two } }) });
    var unrolled_commit = try store.commitGraph(&unrolled, .{ .local = union_one });
    defer unrolled_commit.deinit(testing.allocator);

    try testing.expectEqual(tied_commit.root_idx, unrolled_commit.root_idx);
    try testing.expectEqual(tied_commit.root_idx, unrolled_commit.value_layouts[@backingInt(union_two)]);
}

test "commitGraph gives an unrolled recursive record the same boxed slots" {
    const allocator = std.testing.allocator;
    var store = try Store.init(allocator, .u64);
    defer store.deinit();
    var graph = LayoutGraph{};
    defer graph.deinit(allocator);
    const outer = try graph.reserveNode(allocator);
    const inner = try graph.reserveNode(allocator);
    const fields = try graph.appendFields(allocator, &.{.{ .index = 0, .child = .{ .local = inner } }});
    graph.setNode(outer, .{ .struct_ = fields });
    graph.setNode(inner, .{ .struct_ = fields });
    var commit = try store.commitGraph(&graph, .{ .local = outer });
    defer commit.deinit(allocator);
    try std.testing.expectEqual(commit.value_layouts[@backingInt(inner)], commit.root_idx);
}

test "commitGraph keeps distinct-field recursive struct payloads apart" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // `T = [C0({ f0 : List(T) }), ..., CN({ fN : List(T) })]`: every struct is
    // its own reduced position in one cyclic group.
    const variant_count = 64;
    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);
    const union_node = try graph.reserveNode(testing.allocator);
    const list_node = try graph.reserveNode(testing.allocator);
    graph.setNode(list_node, .{ .list = .{ .local = union_node } });
    var variants: [variant_count]GraphRef = undefined;
    for (&variants, 0..) |*variant, index| {
        const struct_node = try graph.reserveNode(testing.allocator);
        const fields = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
            .{ .index = @intCast(index), .child = .{ .local = list_node } },
        });
        graph.setNode(struct_node, .{ .struct_ = fields });
        variant.* = .{ .local = struct_node };
    }
    graph.setNode(union_node, .{ .tag_union = try graph.appendRefs(testing.allocator, &variants) });

    var analysis_arena = collections.SingleThreadArena.init(testing.allocator);
    defer analysis_arena.deinit();
    const analysis = try Store.RecursiveGraphAnalysis.init(analysis_arena.allocator(), &graph, &store.recursive_digests);
    var seen_keys = std.AutoHashMap(Store.RecursiveGraphAnalysis.RecursiveKey, void).init(testing.allocator);
    defer seen_keys.deinit();
    for (variants) |variant| {
        const key = analysis.keys[@backingInt(variant.local)] orelse return error.MissingRecursiveKey;
        try testing.expect(!seen_keys.contains(key));
        try seen_keys.put(key, {});
    }
    try testing.expect(analysis.keys[@backingInt(union_node)] != null);
    try testing.expect(analysis.keys[@backingInt(list_node)] != null);

    var commit = try store.commitGraph(&graph, .{ .local = union_node });
    defer commit.deinit(testing.allocator);
    try testing.expectEqual(LayoutTag.tag_union, store.getLayout(commit.root_idx).tag);
    try testing.expectEqual(@as(usize, variant_count), store.getTagUnionInfo(store.getLayout(commit.root_idx)).variants.len);
}

test "commitGraph interns a recursive layout identically regardless of how its cycle is shared" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // One union that boxes itself.
    var self_loop = LayoutGraph{};
    defer self_loop.deinit(testing.allocator);
    const loop_union = try self_loop.reserveNode(testing.allocator);
    const loop_box = try self_loop.reserveNode(testing.allocator);
    self_loop.setNode(loop_box, .{ .box = .{ .local = loop_union } });
    const loop_refs = try self_loop.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = loop_box } });
    self_loop.setNode(loop_union, .{ .tag_union = loop_refs });
    var loop_commit = try store.commitGraph(&self_loop, .{ .local = loop_union });
    defer loop_commit.deinit(testing.allocator);

    // Two copies of that union boxing each other: the same unfolding, spelled
    // as a two-node cycle.
    var pair = LayoutGraph{};
    defer pair.deinit(testing.allocator);
    const first_union = try pair.reserveNode(testing.allocator);
    const first_box = try pair.reserveNode(testing.allocator);
    const second_union = try pair.reserveNode(testing.allocator);
    const second_box = try pair.reserveNode(testing.allocator);
    pair.setNode(first_box, .{ .box = .{ .local = second_union } });
    pair.setNode(second_box, .{ .box = .{ .local = first_union } });
    const first_refs = try pair.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = first_box } });
    const second_refs = try pair.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = second_box } });
    pair.setNode(first_union, .{ .tag_union = first_refs });
    pair.setNode(second_union, .{ .tag_union = second_refs });
    var pair_commit = try store.commitGraph(&pair, .{ .local = second_union });
    defer pair_commit.deinit(testing.allocator);

    try testing.expectEqual(loop_commit.root_idx, pair_commit.root_idx);
    try testing.expectEqual(loop_commit.root_idx, pair_commit.value_layouts[@backingInt(first_union)]);
    try testing.expectEqual(loop_commit.value_layouts[@backingInt(loop_box)], pair_commit.value_layouts[@backingInt(first_box)]);
    try testing.expectEqual(loop_commit.value_layouts[@backingInt(loop_box)], pair_commit.value_layouts[@backingInt(second_box)]);
}

test "commitGraph gives an unrolled spelling of a recursive union the union's layout" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // `B = [Leaf, Branch({ f0 : B, f1 : List(B) })]` spelled self-contained,
    // and `A`, the same type spelled with `f0` pointing back to `A` while
    // `f1` points into `B`. `A` and `B` land in separate components, and the
    // root record `{ f0 : A, f1 : List(B) }` is an unrolled `Branch` payload.
    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);
    const record = try graph.reserveNode(testing.allocator);
    const a = try graph.reserveNode(testing.allocator);
    const a_branch = try graph.reserveNode(testing.allocator);
    const b = try graph.reserveNode(testing.allocator);
    const b_branch = try graph.reserveNode(testing.allocator);
    const b_list = try graph.reserveNode(testing.allocator);
    graph.setNode(b_list, .{ .list = .{ .local = b } });
    graph.setNode(b_branch, .{ .struct_ = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = b } },
        .{ .index = 1, .child = .{ .local = b_list } },
    }) });
    graph.setNode(b, .{ .tag_union = try graph.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = b_branch } }) });
    graph.setNode(a_branch, .{ .struct_ = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = a } },
        .{ .index = 1, .child = .{ .local = b_list } },
    }) });
    graph.setNode(a, .{ .tag_union = try graph.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = a_branch } }) });
    graph.setNode(record, .{ .struct_ = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = a } },
        .{ .index = 1, .child = .{ .local = b_list } },
    }) });
    var commit = try store.commitGraph(&graph, .{ .local = record });
    defer commit.deinit(testing.allocator);

    try testing.expectEqual(commit.value_layouts[@backingInt(b)], commit.value_layouts[@backingInt(a)]);
    try testing.expectEqual(commit.value_layouts[@backingInt(b_branch)], commit.value_layouts[@backingInt(a_branch)]);
    try testing.expectEqual(commit.value_layouts[@backingInt(b_branch)], commit.root_idx);

    // `B` alone, committed afresh, is the same layout.
    var alone = LayoutGraph{};
    defer alone.deinit(testing.allocator);
    const alone_b = try alone.reserveNode(testing.allocator);
    const alone_branch = try alone.reserveNode(testing.allocator);
    const alone_list = try alone.reserveNode(testing.allocator);
    alone.setNode(alone_list, .{ .list = .{ .local = alone_b } });
    alone.setNode(alone_branch, .{ .struct_ = try alone.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = alone_b } },
        .{ .index = 1, .child = .{ .local = alone_list } },
    }) });
    alone.setNode(alone_b, .{ .tag_union = try alone.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = alone_branch } }) });
    var alone_commit = try store.commitGraph(&alone, .{ .local = alone_b });
    defer alone_commit.deinit(testing.allocator);
    try testing.expectEqual(commit.value_layouts[@backingInt(b)], alone_commit.root_idx);
}

test "commitGraph gives an unrolled spelling the layout of the committed union it unrolls" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // `B = [Leaf, Branch({ f0 : B, f1 : List(B) })]`, committed on its own.
    var first = LayoutGraph{};
    defer first.deinit(testing.allocator);
    const b = try first.reserveNode(testing.allocator);
    const b_branch = try first.reserveNode(testing.allocator);
    const b_list = try first.reserveNode(testing.allocator);
    first.setNode(b_list, .{ .list = .{ .local = b } });
    first.setNode(b_branch, .{ .struct_ = try first.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = b } },
        .{ .index = 1, .child = .{ .local = b_list } },
    }) });
    first.setNode(b, .{ .tag_union = try first.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = b_branch } }) });
    var first_commit = try store.commitGraph(&first, .{ .local = b });
    defer first_commit.deinit(testing.allocator);
    var first_analysis_arena = collections.SingleThreadArena.init(testing.allocator);
    defer first_analysis_arena.deinit();
    const first_analysis = try Store.RecursiveGraphAnalysis.init(first_analysis_arena.allocator(), &first, &store.recursive_digests);

    // `A`, the same type spelled with `f0` pointing back to `A` while `f1`
    // reaches the committed `B`.
    var second = LayoutGraph{};
    defer second.deinit(testing.allocator);
    const a = try second.reserveNode(testing.allocator);
    const a_branch = try second.reserveNode(testing.allocator);
    const committed_list = try second.addCommitted(
        testing.allocator,
        first_commit.value_layouts[@backingInt(b_list)],
        first_analysis.digests[@backingInt(b_list)].?,
    );
    second.setNode(a_branch, .{ .struct_ = try second.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = a } },
        .{ .index = 1, .child = .{ .local = committed_list } },
    }) });
    second.setNode(a, .{ .tag_union = try second.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = a_branch } }) });
    var second_commit = try store.commitGraph(&second, .{ .local = a });
    defer second_commit.deinit(testing.allocator);

    try testing.expectEqual(first_commit.root_idx, second_commit.root_idx);
}

test "commitGraph keeps distinguishable nodes of one cycle distinct" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // `a` and `b` box each other, but only `b` carries a `u8` payload.
    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);
    const a = try graph.reserveNode(testing.allocator);
    const a_box = try graph.reserveNode(testing.allocator);
    const b = try graph.reserveNode(testing.allocator);
    const b_box = try graph.reserveNode(testing.allocator);
    graph.setNode(a_box, .{ .box = .{ .local = b } });
    graph.setNode(b_box, .{ .box = .{ .local = a } });
    const a_refs = try graph.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = a_box } });
    const b_refs = try graph.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .u8 }, .{ .local = b_box } });
    graph.setNode(a, .{ .tag_union = a_refs });
    graph.setNode(b, .{ .tag_union = b_refs });
    var commit = try store.commitGraph(&graph, .{ .local = a });
    defer commit.deinit(testing.allocator);

    try testing.expect(commit.value_layouts[@backingInt(a)] != commit.value_layouts[@backingInt(b)]);

    // Entering the same cycle at `b` reuses both interned layouts.
    var from_b = LayoutGraph{};
    defer from_b.deinit(testing.allocator);
    const b2 = try from_b.reserveNode(testing.allocator);
    const b2_box = try from_b.reserveNode(testing.allocator);
    const a2 = try from_b.reserveNode(testing.allocator);
    const a2_box = try from_b.reserveNode(testing.allocator);
    from_b.setNode(b2_box, .{ .box = .{ .local = a2 } });
    from_b.setNode(a2_box, .{ .box = .{ .local = b2 } });
    const b2_refs = try from_b.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .u8 }, .{ .local = b2_box } });
    const a2_refs = try from_b.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = a2_box } });
    from_b.setNode(b2, .{ .tag_union = b2_refs });
    from_b.setNode(a2, .{ .tag_union = a2_refs });
    var commit_b = try store.commitGraph(&from_b, .{ .local = b2 });
    defer commit_b.deinit(testing.allocator);

    try testing.expectEqual(commit.value_layouts[@backingInt(b)], commit_b.root_idx);
    try testing.expectEqual(commit.value_layouts[@backingInt(a)], commit_b.value_layouts[@backingInt(a2)]);
}

test "commitGraph collapses interchangeable copies of a recursive closure layout (issue #11072)" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // `copies` unions, each holding one capture-record variant per union
    // that boxes that union: every union, capture record and box is
    // interchangeable with its peers, so the whole graph is one small
    // recursive layout spelled out `copies` times.
    const copies = 6;
    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);
    var unions: [copies]GraphNodeId = undefined;
    var boxes: [copies]GraphNodeId = undefined;
    for (0..copies) |i| {
        unions[i] = try graph.reserveNode(testing.allocator);
        boxes[i] = try graph.reserveNode(testing.allocator);
        graph.setNode(boxes[i], .{ .box = .{ .local = unions[i] } });
    }
    var first_capture: ?GraphNodeId = null;
    for (0..copies) |i| {
        var refs: [copies + 1]GraphRef = undefined;
        refs[0] = .{ .canonical = .zst };
        for (0..copies) |j| {
            const capture = try graph.reserveNode(testing.allocator);
            if (first_capture == null) first_capture = capture;
            const fields = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
                .{ .index = 0, .child = .{ .canonical = .u64 } },
                .{ .index = 1, .child = .{ .local = boxes[j] } },
            });
            graph.setNode(capture, .{ .struct_ = fields });
            refs[j + 1] = .{ .local = capture };
        }
        graph.setNode(unions[i], .{ .tag_union = try graph.appendRefs(testing.allocator, &refs) });
    }
    var commit = try store.commitGraph(&graph, .{ .local = unions[0] });
    defer commit.deinit(testing.allocator);

    for (1..copies) |i| {
        try testing.expectEqual(commit.root_idx, commit.value_layouts[@backingInt(unions[i])]);
        try testing.expectEqual(commit.value_layouts[@backingInt(boxes[0])], commit.value_layouts[@backingInt(boxes[i])]);
    }
    const root = store.getLayout(commit.root_idx);
    try testing.expectEqual(LayoutTag.tag_union, root.tag);
    const info = store.getTagUnionInfo(root);
    try testing.expectEqual(@as(usize, copies + 1), info.variants.len);
    const capture_layout = info.variants.get(1).payload_layout;
    for (2..copies + 1) |variant| {
        try testing.expectEqual(capture_layout, info.variants.get(variant).payload_layout);
    }
    try testing.expectEqual(capture_layout, commit.value_layouts[@backingInt(first_capture.?)]);

    // The store remembers one union, one box and one capture record, not
    // one of each per copy.
    try testing.expectEqual(@as(usize, 3), store.recursiveLayoutKeys().len);
}

test "commitGraph resolves locally built container children inside struct fields" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);

    const list_node = try graph.reserveNode(testing.allocator);
    const struct_node = try graph.reserveNode(testing.allocator);
    graph.setNode(list_node, .{ .list = .{ .canonical = .zst } });
    const fields = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = list_node } },
        .{ .index = 1, .child = .{ .canonical = .u64 } },
    });
    graph.setNode(struct_node, .{ .struct_ = fields });

    var commit = try store.commitGraph(&graph, .{ .local = struct_node });
    defer commit.deinit(testing.allocator);

    const root = store.getLayout(commit.root_idx);
    try testing.expectEqual(LayoutTag.struct_, root.tag);
    const info = store.getStructInfo(root);
    try testing.expectEqual(@as(usize, 2), info.fields.len);
}

test "commitGraph resolves recursive Box back-edges to the union layout itself (issue #8816)" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // RichDoc := [PlainText(Str), Wrapped(Box(RichDoc))]. The recursive
    // reference reaches RichDoc through a Box, and the same shape is committed
    // twice through independently built graphs (as happens when the nominal is
    // reached through different type vars). Every commit must resolve the
    // recursive reference to a Box of the union layout itself, never to an
    // unresolved opaque_ptr placeholder (issue #8816).
    var graph_a = LayoutGraph{};
    defer graph_a.deinit(testing.allocator);
    const union_a = try graph_a.reserveNode(testing.allocator);
    const box_a = try graph_a.reserveNode(testing.allocator);
    graph_a.setNode(box_a, .{ .box = .{ .local = union_a } });
    const refs_a = try graph_a.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .str }, .{ .local = box_a } });
    graph_a.setNode(union_a, .{ .tag_union = refs_a });
    var commit_a = try store.commitGraph(&graph_a, .{ .local = union_a });
    defer commit_a.deinit(testing.allocator);

    var graph_b = LayoutGraph{};
    defer graph_b.deinit(testing.allocator);
    const box_b = try graph_b.reserveNode(testing.allocator);
    const union_b = try graph_b.reserveNode(testing.allocator);
    graph_b.setNode(box_b, .{ .box = .{ .local = union_b } });
    const refs_b = try graph_b.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .str }, .{ .local = box_b } });
    graph_b.setNode(union_b, .{ .tag_union = refs_b });
    var commit_b = try store.commitGraph(&graph_b, .{ .local = union_b });
    defer commit_b.deinit(testing.allocator);

    for ([_]Idx{ commit_a.root_idx, commit_b.root_idx }) |root_idx| {
        const root = store.getLayout(root_idx);
        try testing.expectEqual(LayoutTag.tag_union, root.tag);
        const info = store.getTagUnionInfo(root);
        try testing.expectEqual(@as(usize, 2), info.variants.len);

        try testing.expectEqual(Idx.str, info.variants.get(0).payload_layout);

        const wrapped_layout = store.getLayout(info.variants.get(1).payload_layout);
        try testing.expectEqual(LayoutTag.box, wrapped_layout.tag);
        try testing.expectEqual(root_idx, wrapped_layout.getIdx());

        // Str payload (24 bytes) dominates the Box pointer payload; the
        // 1-byte discriminant lands after it and pads to 8-byte alignment.
        try testing.expectEqual(@as(u32, 32), info.size());
    }
}

/// Commits `T := [Nil, Cons({ t : T, bt : Box(T) })]` and returns the layouts
/// of the `t` and `bt` fields, with the explicit box node reserved first when
/// `box_first`, so the finalizer reaches it before its target.
fn commitRecursionBoxBesideExplicitBox(store: *Store, box_first: bool) Allocator.Error![2]Idx {
    const allocator = std.testing.allocator;
    var graph = LayoutGraph{};
    defer graph.deinit(allocator);
    var box_node: GraphNodeId = undefined;
    if (box_first) box_node = try graph.reserveNode(allocator);
    const union_node = try graph.reserveNode(allocator);
    const cons_node = try graph.reserveNode(allocator);
    if (!box_first) box_node = try graph.reserveNode(allocator);
    graph.setNode(box_node, .{ .box = .{ .local = union_node } });
    graph.setNode(cons_node, .{ .struct_ = try graph.appendFields(allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = union_node } },
        .{ .index = 1, .child = .{ .local = box_node } },
    }) });
    graph.setNode(union_node, .{ .tag_union = try graph.appendRefs(allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = cons_node } }) });
    var commit = try store.commitGraph(&graph, .{ .local = if (box_first) box_node else union_node });
    defer commit.deinit(allocator);
    const cons_struct = store.getLayout(commit.value_layouts[@backingInt(cons_node)]).getStruct().idx;
    return .{
        store.getStructFieldLayoutByOriginalIndex(cons_struct, 0),
        store.getStructFieldLayoutByOriginalIndex(cons_struct, 1),
    };
}

test "commitGraph gives a recursion box and an explicit Box of the same type one layout (issue #12927)" {
    const testing = std.testing;
    for ([_]bool{ true, false }) |box_first| {
        var store = try Store.init(testing.allocator, .u64);
        defer store.deinit();
        const fields = try commitRecursionBoxBesideExplicitBox(&store, box_first);
        try testing.expectEqual(LayoutTag.box, store.getLayout(fields[0]).tag);
        try testing.expectEqual(fields[0], fields[1]);
    }
}

/// What each function of a test chain captures of the previous one.
const ChainLink = enum {
    /// The previous function.
    once,
    /// A record of two copies of the previous function.
    twice,
    /// A tag union whose two variants each hold the previous function.
    either,
};

/// Commits `step_count` function values, each capturing the previous one as
/// `link` says and an `own` value. Returns the size of the last one's captures
/// and whether any capture slot was boxed.
fn commitCaptureChain(store: *Store, step_count: usize, link: ChainLink, own: Idx) Allocator.Error!struct { size: u32, boxed: bool } {
    const allocator = std.testing.allocator;
    var graph = LayoutGraph{};
    defer graph.deinit(allocator);
    var previous: GraphRef = .{ .canonical = own };
    const captures = try allocator.alloc(GraphNodeId, step_count);
    defer allocator.free(captures);
    for (captures) |*capture| {
        const captured: GraphRef = switch (link) {
            .once => previous,
            .twice => .{ .local = try testStructNode(&graph, &.{ previous, previous }) },
            .either => blk: {
                const variants = [_]GraphRef{
                    .{ .local = try testStructNode(&graph, &.{ previous, .{ .canonical = .u8 } }) },
                    .{ .local = try testStructNode(&graph, &.{ previous, .{ .canonical = .u16 } }) },
                };
                const node = try graph.reserveNode(allocator);
                graph.setNode(node, .{ .tag_union = try graph.appendRefs(allocator, &variants) });
                break :blk .{ .local = node };
            },
        };
        capture.* = try graph.reserveNode(allocator);
        graph.setNode(capture.*, .{ .struct_ = try graph.appendFields(allocator, &[_]graph_mod.Field{
            .{ .index = 0, .child = captured, .captures_function = true },
            .{ .index = 1, .child = .{ .canonical = own }, .captures_function = true },
        }) });
        previous = .{ .local = capture.* };
    }
    var commit = try store.commitGraph(&graph, previous);
    defer commit.deinit(allocator);
    var boxed = false;
    for (captures) |capture| {
        const capture_struct = store.getLayout(commit.value_layouts[@backingInt(capture)]).getStruct().idx;
        if (store.getLayout(store.getStructFieldLayoutByOriginalIndex(capture_struct, 0)).tag == .box) boxed = true;
    }
    return .{ .size = store.layoutSize(store.getLayout(commit.root_idx)), .boxed = boxed };
}

fn testStructNode(graph: *LayoutGraph, children: []const GraphRef) Allocator.Error!GraphNodeId {
    const allocator = std.testing.allocator;
    var fields: [2]graph_mod.Field = undefined;
    for (children, fields[0..children.len], 0..) |child, *field, index| field.* = .{ .index = @intCast(index), .child = child };
    const node = try graph.reserveNode(allocator);
    graph.setNode(node, .{ .struct_ = try graph.appendFields(allocator, fields[0..children.len]) });
    return node;
}

test "commitGraph bounds functions that each capture the previous one twice (issue #15068)" {
    const testing = std.testing;
    // Stored inline throughout, the last of 64 would take over 2^64 bytes. A
    // function holds two copies of at most a large part and its own captures.
    for ([_]struct { own: Idx, max_size: u32 }{
        .{ .own = .str, .max_size = 1024 },
        .{ .own = .u64, .max_size = 4096 },
    }) |case| {
        var store = try Store.init(testing.allocator, .u64);
        defer store.deinit();
        const chain = try commitCaptureChain(&store, 64, .twice, case.own);
        try testing.expect(chain.boxed);
        try testing.expect(chain.size <= case.max_size);
    }
}

test "commitGraph boxes the same capture slots at both pointer widths" {
    const testing = std.testing;
    for ([_]usize{ 1, 2, 3, 4, 5, 6, 7, 8, 9, 10 }) |step_count| {
        for ([_]Idx{ .str, .u64 }) |own| {
            var wide = try Store.init(testing.allocator, .u64);
            defer wide.deinit();
            var narrow = try Store.init(testing.allocator, .u32);
            defer narrow.deinit();
            const wide_chain = try commitCaptureChain(&wide, step_count, .twice, own);
            const narrow_chain = try commitCaptureChain(&narrow, step_count, .twice, own);
            try testing.expectEqual(wide_chain.boxed, narrow_chain.boxed);
        }
    }
}

test "commitGraph keeps functions that each capture the previous one once inline" {
    const testing = std.testing;
    for ([_]Idx{ .str, .u64 }) |own| {
        var store = try Store.init(testing.allocator, .u64);
        defer store.deinit();
        const chain = try commitCaptureChain(&store, 64, .once, own);
        try testing.expect(!chain.boxed);
        try testing.expectEqual(65 * store.layoutSize(store.getLayout(own)), chain.size);
    }
}

test "commitGraph keeps functions that capture the previous one in either of two variants inline" {
    const testing = std.testing;
    for ([_]Idx{ .str, .u64 }) |own| {
        var store = try Store.init(testing.allocator, .u64);
        defer store.deinit();
        // Each step adds its own value and, at most, a discriminant and a
        // `U16` that each take a word.
        const chain = try commitCaptureChain(&store, 64, .either, own);
        try testing.expect(!chain.boxed);
        try testing.expect(chain.size <= 65 * (store.layoutSize(store.getLayout(own)) + 16));
    }
}

test "commitGraph lays out a recursive union's nominal record payload as the record itself (issue #13581)" {
    const testing = std.testing;

    // Axis := { first : Node }
    // Node := [Ax(Axis), Win(U64)]
    //
    // A nominal has its backing's layout, so the `Ax` payload is the record
    // stored inline with `first` boxed, whether the graph spells `Axis` and
    // `Node` as nominal nodes over their backings or as the backings alone.
    // A host lays `Node` out from one spelling and compiled code reads it
    // from the other.
    for ([_]bool{ false, true }) |nominal_nodes| {
        var store = try Store.init(testing.allocator, .u64);
        defer store.deinit();

        var graph = LayoutGraph{};
        defer graph.deinit(testing.allocator);
        const union_node = try graph.reserveNode(testing.allocator);
        const record_node = try graph.reserveNode(testing.allocator);
        var node_ref: GraphRef = .{ .local = union_node };
        var axis_ref: GraphRef = .{ .local = record_node };
        if (nominal_nodes) {
            const node_nominal = try graph.reserveNode(testing.allocator);
            const axis_nominal = try graph.reserveNode(testing.allocator);
            graph.setNode(node_nominal, .{ .nominal = node_ref });
            graph.setNode(axis_nominal, .{ .nominal = axis_ref });
            node_ref = .{ .local = node_nominal };
            axis_ref = .{ .local = axis_nominal };
        }
        graph.setNode(record_node, .{ .struct_ = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
            .{ .index = 0, .child = node_ref },
        }) });
        graph.setNode(union_node, .{ .tag_union = try graph.appendRefs(testing.allocator, &[_]GraphRef{ axis_ref, .{ .canonical = .u64 } }) });

        var commit = try store.commitGraph(&graph, node_ref);
        defer commit.deinit(testing.allocator);

        const root = store.getLayout(commit.root_idx);
        try testing.expectEqual(LayoutTag.tag_union, root.tag);
        const info = store.getTagUnionInfo(root);
        try testing.expectEqual(@as(usize, 2), info.variants.len);
        try testing.expectEqual(Idx.u64, info.variants.get(1).payload_layout);

        const ax_payload = store.getLayout(info.variants.get(0).payload_layout);
        try testing.expectEqual(LayoutTag.struct_, ax_payload.tag);
        const first = store.getLayout(store.getStructFieldLayoutByOriginalIndex(ax_payload.getStruct().idx, 0));
        try testing.expectEqual(LayoutTag.box, first.tag);
        try testing.expectEqual(commit.root_idx, first.getIdx());

        try testing.expectEqual(@as(u32, 8), info.discriminant_offset);
        try testing.expectEqual(@as(u32, 16), info.size());
    }
}

test "recursive nominal through Box keeps a single box indirection (issue #8916)" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // Nat := [Zero, Suc(Box(Nat))]. The Suc payload must be exactly one Box
    // whose element is the union layout itself: pattern matching unboxes
    // exactly one level of indirection, so a second Box wrapped around the
    // recursive occurrence would send it through a pointer that is never
    // there (issue #8916).
    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);
    const union_node = try graph.reserveNode(testing.allocator);
    const box_node = try graph.reserveNode(testing.allocator);
    graph.setNode(box_node, .{ .box = .{ .local = union_node } });
    const refs = try graph.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = box_node } });
    graph.setNode(union_node, .{ .tag_union = refs });

    var commit = try store.commitGraph(&graph, .{ .local = union_node });
    defer commit.deinit(testing.allocator);

    // The union itself stays an ordinary tag union; recursion never forces the
    // whole union behind a box.
    const root = store.getLayout(commit.root_idx);
    try testing.expectEqual(LayoutTag.tag_union, root.tag);

    const info = store.getTagUnionInfo(root);
    try testing.expectEqual(@as(usize, 2), info.variants.len);
    try testing.expectEqual(Idx.zst, info.variants.get(0).payload_layout);

    const suc_layout = store.getLayout(info.variants.get(1).payload_layout);
    try testing.expectEqual(LayoutTag.box, suc_layout.tag);
    const box_elem = suc_layout.getIdx();
    try testing.expectEqual(commit.root_idx, box_elem);
    try testing.expectEqual(LayoutTag.tag_union, store.getLayout(box_elem).tag);

    // One pointer of payload, then the 1-byte discriminant, padded to
    // pointer alignment.
    try testing.expectEqual(@as(u32, 8), info.discriminant_offset);
    try testing.expectEqual(@as(u32, 16), info.size());
}

test "layoutSizeAlign computes finite sizes for a recursive union whose record payloads contain List of it (issue #8923)" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // Statement := [
    //     FuncCall({ name: Str, args: List(U64) }),
    //     ForLoop({ identifiers: List(Str), block: List(Statement) }),
    //     IfStatement({ condition: U64, block: List(Statement) }),
    // ]
    // The recursion runs through record fields holding List(Statement); size
    // computation must terminate at the list indirection and keep the
    // recursive element as the union layout itself (issue #8923).
    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);

    const union_node = try graph.reserveNode(testing.allocator);
    const list_stmt_node = try graph.reserveNode(testing.allocator);
    const list_u64_node = try graph.reserveNode(testing.allocator);
    const list_str_node = try graph.reserveNode(testing.allocator);
    const func_call_node = try graph.reserveNode(testing.allocator);
    const for_loop_node = try graph.reserveNode(testing.allocator);
    const if_stmt_node = try graph.reserveNode(testing.allocator);

    graph.setNode(list_stmt_node, .{ .list = .{ .local = union_node } });
    graph.setNode(list_u64_node, .{ .list = .{ .canonical = .u64 } });
    graph.setNode(list_str_node, .{ .list = .{ .canonical = .str } });

    const func_call_fields = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .canonical = .str } },
        .{ .index = 1, .child = .{ .local = list_u64_node } },
    });
    graph.setNode(func_call_node, .{ .struct_ = func_call_fields });

    const for_loop_fields = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = list_str_node } },
        .{ .index = 1, .child = .{ .local = list_stmt_node } },
    });
    graph.setNode(for_loop_node, .{ .struct_ = for_loop_fields });

    const if_stmt_fields = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .canonical = .u64 } },
        .{ .index = 1, .child = .{ .local = list_stmt_node } },
    });
    graph.setNode(if_stmt_node, .{ .struct_ = if_stmt_fields });

    const refs = try graph.appendRefs(testing.allocator, &[_]GraphRef{
        .{ .local = func_call_node },
        .{ .local = for_loop_node },
        .{ .local = if_stmt_node },
    });
    graph.setNode(union_node, .{ .tag_union = refs });

    var commit = try store.commitGraph(&graph, .{ .local = union_node });
    defer commit.deinit(testing.allocator);

    const root = store.getLayout(commit.root_idx);
    try testing.expectEqual(LayoutTag.tag_union, root.tag);

    // Both size entry points terminate and agree.
    const size_align = store.layoutSizeAlign(root);
    const info = store.getTagUnionInfo(root);
    try testing.expectEqual(info.size(), size_align.size);
    try testing.expectEqual(@as(u32, 56), size_align.size);
    try testing.expectEqual(@as(u64, 8), size_align.alignment.toByteUnits());
    try testing.expectEqual(@as(u32, 48), info.discriminant_offset);

    // The recursive record payloads keep List(Statement) as a plain list whose
    // element is the union layout itself (no placeholder, no extra box).
    try testing.expectEqual(@as(usize, 3), info.variants.len);
    const expected_struct_sizes = [_]u32{ 48, 48, 32 };
    const recursive_field = [_]bool{ false, true, true };
    for (0..info.variants.len) |i| {
        const variant_layout = store.getLayout(info.variants.get(i).payload_layout);
        try testing.expectEqual(LayoutTag.struct_, variant_layout.tag);
        const struct_info = store.getStructInfo(variant_layout);
        try testing.expectEqual(expected_struct_sizes[i], struct_info.size());
        if (recursive_field[i]) {
            const block_field = struct_info.fields.get(1);
            try testing.expectEqual(@as(u16, 1), block_field.index);
            const block_layout = store.getLayout(block_field.layout);
            try testing.expectEqual(LayoutTag.list, block_layout.tag);
            try testing.expectEqual(commit.root_idx, block_layout.getIdx());
        }
    }
}

test "issue 12917: lists and boxes on a cycle of their type get queued teardown plans" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // Statement := [
    //     Call({ name: Str, args: List(U64) }),
    //     Loop({ names: List(Str), block: List(Statement) }),
    //     Boxed(Box(Statement)),
    // ]
    var graph = LayoutGraph{};
    defer graph.deinit(testing.allocator);
    const union_node = try graph.reserveNode(testing.allocator);
    const list_stmt_node = try graph.reserveNode(testing.allocator);
    const box_stmt_node = try graph.reserveNode(testing.allocator);
    const list_u64_node = try graph.reserveNode(testing.allocator);
    const list_str_node = try graph.reserveNode(testing.allocator);
    const call_node = try graph.reserveNode(testing.allocator);
    const loop_node = try graph.reserveNode(testing.allocator);
    graph.setNode(list_stmt_node, .{ .list = .{ .local = union_node } });
    graph.setNode(box_stmt_node, .{ .box = .{ .local = union_node } });
    graph.setNode(list_u64_node, .{ .list = .{ .canonical = .u64 } });
    graph.setNode(list_str_node, .{ .list = .{ .canonical = .str } });
    graph.setNode(call_node, .{ .struct_ = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .canonical = .str } },
        .{ .index = 1, .child = .{ .local = list_u64_node } },
    }) });
    graph.setNode(loop_node, .{ .struct_ = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
        .{ .index = 0, .child = .{ .local = list_str_node } },
        .{ .index = 1, .child = .{ .local = list_stmt_node } },
    }) });
    graph.setNode(union_node, .{ .tag_union = try graph.appendRefs(testing.allocator, &[_]GraphRef{
        .{ .local = call_node },
        .{ .local = loop_node },
        .{ .local = box_stmt_node },
    }) });

    var commit = try store.commitGraph(&graph, .{ .local = union_node });
    defer commit.deinit(testing.allocator);
    const statement = commit.root_idx;
    const variants = store.getTagUnionInfo(store.getLayout(statement)).variants;
    const call = variants.get(0).payload_layout;
    const loop = variants.get(1).payload_layout;
    const box_stmt = variants.get(2).payload_layout;
    const loop_fields = store.getStructInfo(store.getLayout(loop)).fields;
    const list_str = loop_fields.get(0).layout;
    const list_stmt = loop_fields.get(1).layout;
    try testing.expectEqual(LayoutTag.list, store.getLayout(list_stmt).tag);
    try testing.expectEqual(statement, store.getLayout(list_stmt).getIdx());
    try testing.expectEqual(LayoutTag.box, store.getLayout(box_stmt).tag);

    // Exactly the layouts a value of which can hold another value of the
    // same layout.
    for ([_]Idx{ statement, loop, list_stmt, box_stmt }) |on_cycle| try testing.expect(store.layoutOnCycle(on_cycle));
    for ([_]Idx{ call, list_str, .str, .u64 }) |off_cycle| try testing.expect(!store.layoutOnCycle(off_cycle));

    // The list and the box on the cycle are torn down through a queue, and
    // their children take it.
    const queued_child: rc_helper.HelperKey = .{ .op = .decref_queued, .layout_idx = statement };
    try testing.expectEqual(queued_child, store.rcHelperPlan(.{ .op = .decref, .layout_idx = list_stmt }).list_decref_queued.child);
    try testing.expectEqual(queued_child, store.rcHelperPlan(.{ .op = .free, .layout_idx = list_stmt }).list_free_queued.child);
    try testing.expectEqual(queued_child, store.rcHelperPlan(.{ .op = .decref_queued, .layout_idx = list_stmt }).list_decref_queued.child);
    try testing.expectEqual(queued_child, store.rcHelperPlan(.{ .op = .decref, .layout_idx = box_stmt }).box_decref_queued.child);
    try testing.expectEqual(queued_child, store.rcHelperPlan(.{ .op = .free, .layout_idx = box_stmt }).box_free_queued.child);
    try testing.expectEqual(std.meta.Tag(rc_helper.Plan).list_incref, std.meta.activeTag(store.rcHelperPlan(.{ .op = .incref, .layout_idx = list_stmt })));

    // A list on no cycle keeps its plan and its plain child.
    const list_str_plan = store.rcHelperPlan(.{ .op = .decref, .layout_idx = list_str }).list_decref;
    try testing.expectEqual(rc_helper.HelperKey{ .op = .decref, .layout_idx = .str }, list_str_plan.child.?);

    // A helper between two queued teardowns passes the queue only to the
    // children on a cycle.
    const union_plan = store.rcHelperPlan(.{ .op = .decref, .layout_idx = statement }).tag_union;
    try testing.expectEqual(rc_helper.HelperKey{ .op = .decref, .layout_idx = call }, store.rcHelperTagUnionVariantPlan(union_plan, 0).?);
    try testing.expectEqual(rc_helper.HelperKey{ .op = .decref_queued, .layout_idx = loop }, store.rcHelperTagUnionVariantPlan(union_plan, 1).?);
    try testing.expectEqual(rc_helper.HelperKey{ .op = .decref_queued, .layout_idx = box_stmt }, store.rcHelperTagUnionVariantPlan(union_plan, 2).?);
    const loop_plan = store.rcHelperPlan(.{ .op = .decref_queued, .layout_idx = loop }).struct_;
    var queued_fields: usize = 0;
    var plain_fields: usize = 0;
    for (0..store.rcHelperStructFieldCount(loop_plan)) |field_index| {
        const field_plan = store.rcHelperStructFieldPlan(loop_plan, @intCast(field_index)) orelse continue;
        if (field_plan.child.layout_idx == list_stmt) {
            try testing.expectEqual(rc_helper.RcOp.decref_queued, field_plan.child.op);
            queued_fields += 1;
        } else {
            try testing.expectEqual(rc_helper.RcOp.decref, field_plan.child.op);
            plain_fields += 1;
        }
    }
    try testing.expectEqual(@as(usize, 1), queued_fields);
    try testing.expectEqual(@as(usize, 1), plain_fields);

    // An increment reaches only the counts a value holds directly, so its
    // children never take a queue.
    const incref_plan = store.rcHelperPlan(.{ .op = .incref, .layout_idx = statement }).tag_union;
    try testing.expectEqual(rc_helper.HelperKey{ .op = .incref, .layout_idx = loop }, store.rcHelperTagUnionVariantPlan(incref_plan, 1).?);
}

test "commitGraph resolves an unrolled copy against a committed leaf to the recursive layout (issue 11693)" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // `T = [Z, Box(T)]` tied directly.
    var tied = LayoutGraph{};
    defer tied.deinit(testing.allocator);
    const tied_union = try tied.reserveNode(testing.allocator);
    const tied_box = try tied.reserveNode(testing.allocator);
    tied.setNode(tied_box, .{ .box = .{ .local = tied_union } });
    tied.setNode(tied_union, .{ .tag_union = try tied.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = tied_box } }) });
    var tied_commit = try store.commitGraph(&tied, .{ .local = tied_union });
    defer tied_commit.deinit(testing.allocator);
    const box_digest = tied_commit.digests[@backingInt(tied_box)] orelse return error.MissingDigest;

    // A later graph unrolls one step, `U = [Z, Box(T)]`, reusing the committed
    // `Box(T)` as a digest-carrying leaf instead of re-expanding it.
    var unrolled = LayoutGraph{};
    defer unrolled.deinit(testing.allocator);
    const leaf = try unrolled.addCommitted(testing.allocator, tied_commit.value_layouts[@backingInt(tied_box)], box_digest);
    const outer = try unrolled.reserveNode(testing.allocator);
    unrolled.setNode(outer, .{ .tag_union = try unrolled.appendRefs(testing.allocator, &[_]GraphRef{ .{ .canonical = .zst }, .{ .local = leaf } }) });
    var unrolled_commit = try store.commitGraph(&unrolled, .{ .local = outer });
    defer unrolled_commit.deinit(testing.allocator);

    try testing.expectEqual(tied_commit.root_idx, unrolled_commit.root_idx);
    try testing.expectEqualSlices(u8, &tied_commit.digests[@backingInt(tied_union)].?, &unrolled_commit.digests[@backingInt(outer)].?);
}

fn testDoublingStruct(store: *Store, leaf: Idx, doublings: usize) std.mem.Allocator.Error!Idx {
    var payload = leaf;
    for (0..doublings) |_| {
        payload = try store.putStructFields(&[_]StructField{
            .{ .index = 0, .layout = payload },
            .{ .index = 1, .layout = payload },
        });
    }
    return payload;
}

fn expectTagUnionMetrics(store: *Store, tag_union: Idx, offset32: u32, offset64: u32, size32: u32, size64: u32) error{TestExpectedEqual}!void {
    const testing = std.testing;
    try testing.expectEqual(LayoutTag.tag_union, store.getLayout(tag_union).tag);
    const data = store.getTagUnionData(store.getLayout(tag_union).getTagUnion().idx);
    try testing.expectEqual(offset32, data.discriminant_offset.get(.u32));
    try testing.expectEqual(offset64, data.discriminant_offset.get(.u64));
    try testing.expectEqual(size32, data.size.get(.u32));
    try testing.expectEqual(size64, data.size.get(.u64));
}

test "tag union discriminant offsets beyond 16 bits are committed exactly" {
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // 13 doublings of an 8-byte I64 give a 65,536-byte payload, so the
    // discriminant sits at offset 65,536.
    const payload_64k = try testDoublingStruct(&store, Idx.u64, 13);
    try testing.expectEqual(@as(u32, 65_536), store.layoutSize(store.getLayout(payload_64k)));
    const model = try store.putTagUnion(&[_]Idx{ .zst, payload_64k });
    try expectTagUnionMetrics(&store, model, 65_536, 65_536, 65_544, 65_544);
    try testing.expectEqual(@as(u32, 65_536), store.getTagUnionInfo(store.getLayout(model)).discriminant_offset);

    // Byte-aligned fields of 2^15, 2^14, ..., 2^0 bytes give a 65,535-byte
    // payload, putting the discriminant at the last offset below 2^16.
    var byte_fields: [16]StructField = undefined;
    for (&byte_fields, 0..) |*field, i| {
        field.* = .{ .index = @intCast(i), .layout = try testDoublingStruct(&store, Idx.u8, i) };
    }
    const payload_64k_minus_1 = try store.putStructFields(&byte_fields);
    try testing.expectEqual(@as(u32, 65_535), store.layoutSize(store.getLayout(payload_64k_minus_1)));
    const below = try store.putTagUnion(&[_]Idx{ .zst, payload_64k_minus_1 });
    try expectTagUnionMetrics(&store, below, 65_535, 65_535, 65_536, 65_536);

    // A 16-byte-aligned payload of 65,536 bytes rounds the union up to its
    // 16-byte alignment.
    const payload_i128 = try testDoublingStruct(&store, Idx.i128, 12);
    const aligned = try store.putTagUnion(&[_]Idx{ .zst, payload_i128 });
    try expectTagUnionMetrics(&store, aligned, 65_536, 65_536, 65_552, 65_552);

    // A Str alongside the 65,536-byte payload is 12 bytes on 32-bit targets
    // (padded to the struct's 8-byte alignment) and 24 bytes on 64-bit
    // targets, so the two offsets differ.
    const payload_with_str = try store.putStructFields(&[_]StructField{
        .{ .index = 0, .layout = payload_64k },
        .{ .index = 1, .layout = Idx.str },
    });
    const with_str = try store.putTagUnion(&[_]Idx{ .zst, payload_with_str });
    try expectTagUnionMetrics(&store, with_str, 65_552, 65_560, 65_560, 65_568);
}

test "a list or box of holes accepts any list or box, alone or inside a struct" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const hole = try store.insertLayout(Layout.hole());
    const list_of_holes = try store.insertList(hole);
    const box_of_holes = try store.insertBox(hole);
    const list_of_strs = try store.insertList(.str);
    const box_of_u64 = try store.insertBox(.u64);
    const list_of_zsts = try store.insertLayout(Layout.listOfZst());

    // A list of holes is an ordinary list, not a list of zero-sized items.
    try testing.expectEqual(LayoutTag.list, store.getLayout(list_of_holes).tag);
    try testing.expectEqual(@as(?Idx, null), store.builtinListAbi(list_of_holes).elem_layout_idx);
    try testing.expect(store.layoutHoldsHole(list_of_holes));
    try testing.expect(!store.layoutHoldsHole(list_of_strs));

    try testing.expect(try store.acceptsAtHoles(testing.allocator, list_of_strs, list_of_holes));
    try testing.expect(!try store.acceptsAtHoles(testing.allocator, list_of_zsts, list_of_holes));
    try testing.expect(try store.acceptsAtHoles(testing.allocator, box_of_u64, box_of_holes));
    try testing.expect(!try store.acceptsAtHoles(testing.allocator, box_of_u64, list_of_holes));
    try testing.expect(!try store.acceptsAtHoles(testing.allocator, list_of_holes, list_of_strs));
    try testing.expect(!try store.acceptsAtHoles(testing.allocator, .u64, list_of_holes));

    const shaped = try store.putStructFields(&.{
        .{ .index = 0, .layout = list_of_holes },
        .{ .index = 1, .layout = .u64 },
    });
    const concrete = try store.putStructFields(&.{
        .{ .index = 0, .layout = list_of_strs },
        .{ .index = 1, .layout = .u64 },
    });
    const mismatched = try store.putStructFields(&.{
        .{ .index = 0, .layout = list_of_strs },
        .{ .index = 1, .layout = .u32 },
    });
    try testing.expect(try store.acceptsAtHoles(testing.allocator, concrete, shaped));
    try testing.expect(!try store.acceptsAtHoles(testing.allocator, mismatched, shaped));

    // A list or box whose items hold a hole accepts one whose items it accepts.
    const list_of_shaped = try store.insertList(shaped);
    try testing.expect(try store.acceptsAtHoles(testing.allocator, try store.insertList(concrete), list_of_shaped));
    try testing.expect(!try store.acceptsAtHoles(testing.allocator, try store.insertList(mismatched), list_of_shaped));
    try testing.expect(!try store.acceptsAtHoles(testing.allocator, try store.insertBox(concrete), list_of_shaped));
    try testing.expect(!try store.acceptsAtHoles(testing.allocator, list_of_zsts, list_of_shaped));
    try testing.expect(try store.acceptsAtHoles(testing.allocator, try store.insertBox(list_of_strs), try store.insertBox(list_of_holes)));

    // A padding field has its type's layout, so it meets holes too.
    const padded_shaped = try store.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = list_of_holes, .is_padding = true },
    });
    const padded_concrete = try store.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = list_of_strs, .is_padding = true },
    });
    try testing.expect(try store.acceptsAtHoles(testing.allocator, padded_concrete, padded_shaped));
}

// repro for https://github.com/roc-lang/roc/issues/14078
test "a layout holds a hole at any depth" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const hole = try store.insertLayout(Layout.hole());
    const list_of_holes = try store.insertList(hole);
    const list_of_strs = try store.insertList(.str);

    const shaped = try store.putStructFields(&.{
        .{ .index = 0, .layout = .u64 },
        .{ .index = 1, .layout = list_of_holes },
    });
    const nested = try store.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = shaped },
    });
    const concrete = try store.putStructFields(&.{
        .{ .index = 0, .layout = .u64 },
        .{ .index = 1, .layout = list_of_strs },
    });
    for ([_]Idx{ hole, list_of_holes, shaped, nested, try store.insertList(shaped), try store.insertBox(nested), try store.insertList(list_of_holes) }) |holds| {
        try testing.expect(store.layoutHoldsHole(holds));
    }
    for ([_]Idx{ .u64, .str, .zst, .bool, list_of_strs, concrete, try store.insertList(concrete), try store.insertBox(list_of_strs) }) |holds_none| {
        try testing.expect(!store.layoutHoldsHole(holds_none));
    }

    // Rec(a) := { children : List(Rec(a)), items : List(a) }
    for ([_]Idx{ list_of_holes, list_of_strs }) |items| {
        var graph = LayoutGraph{};
        defer graph.deinit(testing.allocator);
        const record_node = try graph.reserveNode(testing.allocator);
        const children_node = try graph.reserveNode(testing.allocator);
        graph.setNode(children_node, .{ .list = .{ .local = record_node } });
        graph.setNode(record_node, .{ .struct_ = try graph.appendFields(testing.allocator, &[_]graph_mod.Field{
            .{ .index = 0, .child = .{ .local = children_node } },
            .{ .index = 1, .child = .{ .canonical = items } },
        }) });
        var commit = try store.commitGraph(&graph, .{ .local = record_node });
        defer commit.deinit(testing.allocator);
        for (commit.value_layouts) |member| {
            try testing.expect(store.layoutOnCycle(member));
            try testing.expectEqual(items == list_of_holes, store.layoutHoldsHole(member));
        }
        try testing.expectEqual(items == list_of_holes, store.layoutHoldsHole(try store.insertList(commit.root_idx)));
    }
}

/// Whether three counts measured at sizes growing by the same factor twice
/// grow no faster than the size: the second increase is at most the factor
/// times the first, plus the count at the smallest size for fixed costs.
fn testGrowsLinearly(name: []const u8, sizes: [3]usize, counts: [3]u64) error{TestUnexpectedResult}!void {
    const first_increase = counts[1] -| counts[0];
    const second_increase = counts[2] -| counts[1];
    const factor = (sizes[2] - sizes[1]) / (sizes[1] - sizes[0]);
    if (second_increase > factor * first_increase + counts[0]) {
        std.debug.print("{s} at sizes {any}: {any}\n", .{ name, sizes, counts });
        return error.TestUnexpectedResult;
    }
}

// repro for https://github.com/roc-lang/roc/issues/13531
test "acceptsAtHoles compares each distinct pair of a doubling struct once" {
    if (builtin.mode != .debug) return;
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const list_of_holes = try store.insertList(try store.insertLayout(Layout.hole()));
    const list_of_strs = try store.insertList(.str);

    // `S_0 = List(_)` and `S_{k+1} = { x: S_k, y: S_k }` is D + 1 distinct
    // layouts, though S_D has 2^D paths to its leaf.
    const depths = [_]usize{ 5, 10, 20 };
    var pairs: [depths.len]u64 = undefined;
    for (depths, &pairs) |depth, *count| {
        const actual = try testDoublingStruct(&store, list_of_strs, depth);
        const expected = try testDoublingStruct(&store, list_of_holes, depth);
        const before = work_counts.accepts_at_holes_pairs;
        try testing.expect(try store.acceptsAtHoles(testing.allocator, actual, expected));
        count.* = work_counts.accepts_at_holes_pairs - before;
    }
    try testGrowsLinearly("acceptsAtHoles pairs", depths, pairs);
}

// repro for https://github.com/roc-lang/roc/issues/13531
test "numbering a wide struct's ownership slots reads each field a constant number of times" {
    if (builtin.mode != .debug) return;
    const testing = std.testing;
    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    // Every field is a refcounted struct, so each one expands into two slots.
    const inner = try store.putStructFields(&.{
        .{ .index = 0, .layout = .str },
        .{ .index = 1, .layout = .str },
    });
    const widths = [_]usize{ 16, 32, 64 };
    var reads: [widths.len]u64 = undefined;
    for (widths, &reads) |width, *count| {
        var fields: [64]StructField = undefined;
        for (fields[0..width], 0..) |*field, i| field.* = .{ .index = @intCast(i), .layout = inner };
        const outer = try store.putStructFields(fields[0..width]);

        var slots = std.ArrayList(Store.RcSlot).empty;
        defer slots.deinit(testing.allocator);
        const before = work_counts.ownership_slot_field_reads;
        try store.appendRcSlots(testing.allocator, outer, 0, &slots);
        count.* = work_counts.ownership_slot_field_reads - before;

        try testing.expectEqual(2 * width, slots.items.len);
        for (slots.items, 0..) |slot, i| try testing.expectEqual(Store.RcSlot{ .slot = @intCast(i), .layout = .str }, slot);
    }
    try testGrowsLinearly("ownership slot field reads", widths, reads);
}

// repro for https://github.com/roc-lang/roc/issues/13531
test "committing a wide struct whose fields reach a cycle checks each field a constant number of times" {
    if (builtin.mode != .debug) return;
    const testing = std.testing;

    const widths = [_]usize{ 16, 32, 64 };
    var checks: [widths.len]u64 = undefined;
    for (widths, &checks) |width, *count| {
        var store = try Store.init(testing.allocator, .u64);
        defer store.deinit();
        var graph = LayoutGraph{};
        defer graph.deinit(testing.allocator);

        // `wide` has one field per `reaching` struct. Each `reaching` struct
        // holds the recursive record `cycle` and one field at an index of its
        // own, so no two of them are interchangeable. The fields resolve one
        // at a time, first field first.
        const wide = try graph.reserveNode(testing.allocator);
        const cycle = try graph.reserveNode(testing.allocator);
        const cycle_fields = try graph.appendFields(testing.allocator, &.{
            .{ .index = 0, .child = .{ .local = cycle } },
            .{ .index = 1, .child = .{ .canonical = .str } },
        });
        graph.setNode(cycle, .{ .struct_ = cycle_fields });
        var wide_fields: [64]graph_mod.Field = undefined;
        for (0..width) |i| {
            const reaching = try graph.reserveNode(testing.allocator);
            const reaching_fields = try graph.appendFields(testing.allocator, &.{
                .{ .index = 0, .child = .{ .local = cycle } },
                .{ .index = @intCast(1 + i), .child = .{ .canonical = .u64 } },
            });
            graph.setNode(reaching, .{ .struct_ = reaching_fields });
            wide_fields[width - 1 - i] = .{ .index = @intCast(width - 1 - i), .child = .{ .local = reaching } };
        }
        graph.setNode(wide, .{ .struct_ = try graph.appendFields(testing.allocator, wide_fields[0..width]) });

        const before = work_counts.commit_graph_child_checks;
        var commit = try store.commitGraph(&graph, .{ .local = wide });
        defer commit.deinit(testing.allocator);
        count.* = work_counts.commit_graph_child_checks - before;

        try testing.expectEqual(width, store.getStructInfo(store.getLayout(commit.root_idx)).fields.len);
    }
    try testGrowsLinearly("commitGraph child checks", widths, checks);
}

test "RC helper plans are noop exactly for layouts without refcounted data" {
    const testing = std.testing;

    var store = try Store.init(testing.allocator, .u64);
    defer store.deinit();

    const plain_struct = try store.putStructFields(&[_]StructField{
        .{ .index = 0, .layout = .u8 },
        .{ .index = 1, .layout = .u64 },
    });
    const str_struct = try store.putStructFields(&[_]StructField{
        .{ .index = 0, .layout = .u64 },
        .{ .index = 1, .layout = .str },
    });
    const elems = [_]Idx{
        .bool,
        .str,
        .u64,
        .dec,
        .opaque_ptr,
        .zst,
        .u8x16,
        try store.insertList(.u64),
        try store.insertList(.str),
        try store.insertBox(.u64),
        try store.insertBox(.str),
        try store.insertBox(.zst),
        try store.insertPtr(.str),
        try store.insertErasedCallable(),
        plain_struct,
        str_struct,
        try store.putTagUnion(&[_]Idx{ .zst, .u64 }),
        try store.putTagUnion(&[_]Idx{ .zst, str_struct }),
    };

    for (elems) |elem| {
        const contains_refcounted = store.layoutContainsRefcounted(store.getLayout(elem));
        for ([_]rc_helper.RcOp{ .incref, .decref, .free, .host_drop }) |op| {
            const plan = store.rcHelperPlan(.{ .op = op, .layout_idx = elem });
            try testing.expectEqual(!contains_refcounted, plan == .noop);
        }

        // A list builtin's "items are refcounted" flag agrees with whether
        // its item callbacks exist.
        const list = try store.insertList(elem);
        if (store.getLayout(list).tag != .list) continue;
        const abi = store.builtinListAbi(list);
        const item_plan = store.rcHelperPlan(.{ .op = .decref, .layout_idx = abi.elem_layout_idx.? });
        try testing.expectEqual(abi.contains_refcounted, item_plan != .noop);
    }
}
