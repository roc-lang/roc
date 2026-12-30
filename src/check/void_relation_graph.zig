//! Decides which rejections only follow from another one.
//!
//! Checking records what made each erroneous value erroneous: the relation
//! that rejected it, or the values it was built from. A relation that read an
//! erroneous value relates to nothing, so its own reports follow from whatever
//! made the value erroneous. The graph here holds those facts: a node for each
//! value, for each group of values read together, and for each relation, whose
//! sources are what makes the node erroneous.
//!
//! Relations can reject values that each other reads. In `(a, b) = (1, 2)`, a
//! use of `a` that rejects the `1` and a use of `b` that rejects the `2` each
//! make the whole tuple, and so both names, erroneous. Neither rejection
//! follows from the other, since both literals are wrong whichever use is
//! corrected. Such relations are exactly the ones in one strongly connected
//! component, so a node follows from another rejection only when it stays
//! erroneous without the rejections of its own component.

const std = @import("std");
const collections = @import("collections");

const Allocator = std.mem.Allocator;

const Self = @This();

kinds: std.ArrayListUnmanaged(Kind) = .empty,
edges: std.ArrayListUnmanaged(Edge) = .empty,

/// A node's position in `kinds`.
pub const Node = enum(u32) { _ };

/// When a node is erroneous.
pub const Kind = enum {
    /// When any of its sources is.
    any,
    /// When it has sources and every one of them is.
    all,
    /// Always: something was rejected here. Its sources are what the
    /// rejecting relation read, which places it in their component when
    /// they are erroneous because of it.
    rejection,
};

const Edge = struct { node: Node, source: Node };

pub fn deinit(self: *Self, gpa: Allocator) void {
    self.kinds.deinit(gpa);
    self.edges.deinit(gpa);
}

/// Add a node with no sources.
pub fn addNode(self: *Self, gpa: Allocator, kind: Kind) Allocator.Error!Node {
    const node: Node = @fromBackingInt(std.math.cast(u32, self.kinds.items.len) orelse return error.OutOfMemory);
    try self.kinds.append(gpa, kind);
    return node;
}

/// Make `source` one of the things that make `node` erroneous.
pub fn addSource(self: *Self, gpa: Allocator, node: Node, source: Node) Allocator.Error!void {
    try self.edges.append(gpa, .{ .node = node, .source = source });
}

/// The nodes that are erroneous because of a rejection outside their own
/// strongly connected component, allocated in `arena`. A rejection is
/// never in the set. The time taken grows with the graph's size alone.
pub fn consequences(self: *const Self, arena: Allocator) Allocator.Error!std.DynamicBitSetUnmanaged {
    const node_count = self.kinds.items.len;
    const readers = try self.adjacency(arena, null);
    const source_counts = try arena.alloc(u32, node_count);
    @memset(source_counts, 0);
    for (self.edges.items) |edge| source_counts[@backingInt(edge.node)] += 1;

    // Which nodes are erroneous at all.
    const missing = try arena.alloc(u32, node_count);
    var work: std.ArrayListUnmanaged(u32) = .empty;
    var erroneous = try std.DynamicBitSetUnmanaged.initEmpty(arena, node_count);
    for (self.kinds.items, missing, source_counts, 0..) |kind, *count, sources, node| {
        count.* = if (kind == .all) sources else 1;
        if (kind != .rejection) continue;
        erroneous.set(node);
        try work.append(arena, @intCast(node));
    }
    while (work.pop()) |source| {
        for (readers.group(source)) |node| {
            if (erroneous.isSet(node)) continue;
            missing[node] -= 1;
            if (missing[node] != 0) continue;
            erroneous.set(node);
            try work.append(arena, node);
        }
    }

    const erroneous_readers = try self.adjacency(arena, &erroneous);
    const erroneous_sources = try collections.CsrGroups(u32).transpose(arena, erroneous_readers.starts, erroneous_readers.items);
    const components = try collections.scc.compute(
        arena,
        erroneous_readers.starts,
        erroneous_readers.items,
        erroneous_sources.starts,
        erroneous_sources.items,
    );

    // Which of them stay erroneous without their own component's
    // rejections.
    var outside = try std.DynamicBitSetUnmanaged.initEmpty(arena, node_count);
    for (self.kinds.items, missing, source_counts, 0..) |kind, *count, sources, node| {
        count.* = if (kind == .all) sources else 1;
        if (kind == .rejection or !erroneous.isSet(node)) continue;
        for (erroneous_sources.group(node)) |source| {
            if (components.component_of[source] == components.component_of[node]) continue;
            count.* -= 1;
            if (count.* == 0) break;
        }
        if (count.* != 0) continue;
        outside.set(node);
        try work.append(arena, @intCast(node));
    }
    while (work.pop()) |source| {
        for (erroneous_readers.group(source)) |node| {
            if (self.kinds.items[node] == .rejection or outside.isSet(node)) continue;
            if (components.component_of[source] != components.component_of[node]) continue;
            missing[node] -= 1;
            if (missing[node] != 0) continue;
            outside.set(node);
            try work.append(arena, node);
        }
    }
    return outside;
}

/// Each node's readers, from the edges whose ends are both in `among`.
fn adjacency(
    self: *const Self,
    arena: Allocator,
    among: ?*const std.DynamicBitSetUnmanaged,
) Allocator.Error!collections.CsrGroups(u32) {
    var readers = collections.CsrGroups(u32).Builder.init(self.kinds.items.len);
    for (self.edges.items) |edge| {
        const node = @backingInt(edge.node);
        const source = @backingInt(edge.source);
        if (among) |nodes| if (!nodes.isSet(node) or !nodes.isSet(source)) continue;
        try readers.add(arena, source, node);
    }
    return try readers.build(arena);
}

/// A graph under test, and an arena for what it computes.
const TestGraph = struct {
    arena: std.heap.ArenaAllocator,
    graph: Self = .{},

    fn init() TestGraph {
        return .{ .arena = std.heap.ArenaAllocator.init(std.testing.allocator) };
    }

    fn node(self: *TestGraph, kind: Self.Kind, sources: []const Self.Node) Allocator.Error!Self.Node {
        const added = try self.graph.addNode(self.arena.allocator(), kind);
        for (sources) |source| try self.read(added, source);
        return added;
    }

    fn read(self: *TestGraph, reader: Self.Node, source: Self.Node) Allocator.Error!void {
        try self.graph.addSource(self.arena.allocator(), reader, source);
    }

    fn expectConsequences(self: *TestGraph, expected: []const Self.Node) (Allocator.Error || error{TestExpectedEqual})!void {
        const found = try self.graph.consequences(self.arena.allocator());
        for (0..self.graph.kinds.items.len) |index| {
            const wanted = for (expected) |wanted_node| {
                if (@backingInt(wanted_node) == index) break true;
            } else false;
            try std.testing.expectEqual(wanted, found.isSet(index));
        }
    }
};

test "a value its only reader rejected does not follow from another rejection" {
    var t = TestGraph.init();
    defer t.arena.deinit();
    const relation = try t.node(.rejection, &.{});
    const value = try t.node(.any, &.{relation});
    try t.read(relation, value);
    try t.expectConsequences(&.{});
}

test "a relation that only reads a rejected value follows from its rejection" {
    var t = TestGraph.init();
    defer t.arena.deinit();
    const rejecting = try t.node(.rejection, &.{});
    const value = try t.node(.any, &.{rejecting});
    try t.read(rejecting, value);
    const reading = try t.node(.any, &.{value});
    try t.expectConsequences(&.{reading});
}

test "relations that reject parts of one value do not follow from each other" {
    var t = TestGraph.init();
    defer t.arena.deinit();
    const first = try t.node(.rejection, &.{});
    const second = try t.node(.rejection, &.{});
    const first_part = try t.node(.any, &.{first});
    const second_part = try t.node(.any, &.{second});
    const whole = try t.node(.any, &.{ first_part, second_part });
    try t.read(first, whole);
    try t.read(second, whole);
    try t.expectConsequences(&.{});
}

test "a rejection outside a component makes what the component reads follow from it" {
    var t = TestGraph.init();
    defer t.arena.deinit();
    const outer = try t.node(.rejection, &.{});
    const first = try t.node(.rejection, &.{});
    const second = try t.node(.rejection, &.{});
    const whole = try t.node(.any, &.{ outer, first, second });
    try t.read(first, whole);
    try t.read(second, whole);
    try t.expectConsequences(&.{whole});
}

test "values read together follow from another rejection only when each one does" {
    var t = TestGraph.init();
    defer t.arena.deinit();
    const outer = try t.node(.rejection, &.{});
    const own = try t.node(.rejection, &.{});
    const outer_branch = try t.node(.any, &.{outer});
    const own_branch = try t.node(.any, &.{own});
    const conditional = try t.node(.all, &.{ outer_branch, own_branch });
    try t.read(own, conditional);
    // Without the relation that reads the conditional, one branch is valid.
    try t.expectConsequences(&.{outer_branch});
}

test "a conditional with a valid branch joins no component and has no consequences" {
    var t = TestGraph.init();
    defer t.arena.deinit();
    const outer = try t.node(.rejection, &.{});
    const outer_branch = try t.node(.any, &.{outer});
    const valid_branch = try t.node(.any, &.{});
    const conditional = try t.node(.all, &.{ outer_branch, valid_branch });
    _ = try t.node(.any, &.{conditional});
    try t.expectConsequences(&.{outer_branch});
}
