//! Intern the completed Boxy descriptor graph, not the semantic types used
//! to build it. Only descriptor data participates: in particular an override
//! names an exact callable (including its captures), and a names block remains
//! a separate operand of inspection.

const std = @import("std");
const base = @import("base");
const collections = @import("collections");
const LirProgram = @import("lir_core").Program;
const digest = base.recursive_digest;
const Allocator = std.mem.Allocator;
const Exports = std.ArrayList(LirProgram.StaticDataExport);

/// Recorded by the producer in export order. A descriptor can become a
/// distinct capture record after reservation, so consult `distinct` only
/// once all consumers have registered their uses.
pub const Node = struct {
    index: u32,
    kind: enum(u8) { descriptor, fields, variants, methods },
};

/// Use the same infinite unfolding for a self-reference, a mutually
/// recursive group and a rolled-out copy of the same descriptor.
pub fn intern(allocator: Allocator, exports: *Exports, nodes: []const Node) Allocator.Error!void {
    if (nodes.len < 2) return;
    var graph = digest.Graph.init(allocator);
    defer graph.deinit();
    const ids = try allocator.alloc(collections.OptionalU32, exports.items.len);
    defer allocator.free(ids);
    @memset(ids, .none);
    for (nodes) |node| {
        if (exports.items[node.index].distinct == null) ids[node.index] = .some(try graph.addNode());
    }
    if (graph.nodeCount() < 2) return;

    // Bytes include all target-width header flags, field and variant data
    // and any RC trailer. The producer writes pointers as zeroes and records
    // their relocations in field order, including the final Methods pointer.
    for (nodes) |node| {
        const id = ids[node.index].get() orelse continue;
        const item = exports.items[node.index];
        std.debug.assert(item.value_id == null and item.symbol_offset == 0);
        graph.beginNode(id);
        var hash = base.TypeDigestHasher.init();
        hash.update(&.{@backingInt(node.kind)});
        digest.writeU32(&hash, item.alignment);
        digest.writeBytes(&hash, item.bytes);
        for (item.relocations) |rel| {
            std.debug.assert(rel.kind == .address and rel.target == .data_symbol);
            digest.writeU32(&hash, @intCast(rel.offset));
            digest.writeU32(&hash, @intCast(rel.addend));
            const target = @backingInt(rel.target.data_symbol);
            if (node.kind == .methods) {
                // This is an edge out of the descriptor graph. The callable
                // interner owns its identity, local to this lowering.
                digest.writeU32(&hash, target);
            } else {
                try graph.putChild(.{ .node = ids[target].get().? });
            }
        }
        graph.endNode(id, hash.finalResult());
    }
    var settled = digest.Settled.init(allocator, "roc.boxy.descriptor.v1");
    defer settled.deinit();
    try graph.resolve(&settled, null);

    // Always keep the first export, never a hash table iteration winner.
    var first = std.AutoHashMapUnmanaged(digest.Identity, u32).empty;
    defer first.deinit(allocator);
    try first.ensureTotalCapacity(allocator, graph.nodeCount());
    const remap = try allocator.alloc(u32, exports.items.len);
    defer allocator.free(remap);
    var kept: u32 = 0;
    for (exports.items, ids, remap, 0..) |item, maybe_id, *dest, index| {
        if (maybe_id.get()) |id| {
            const entry = first.getOrPutAssumeCapacity(graph.digest(id));
            if (entry.found_existing) {
                dest.* = entry.value_ptr.*;
                allocator.free(item.symbol_name);
                allocator.free(item.bytes);
                allocator.free(item.relocations);
                continue;
            }
            entry.value_ptr.* = kept;
        }
        dest.* = kept;
        if (kept != index) exports.items[kept] = item;
        kept += 1;
    }
    if (kept == exports.items.len) return;
    exports.shrinkRetainingCapacity(kept);

    // Slots already occur in LIR, and retained producer records use their
    // original identities. Only export indices and borrowed names change,
    // including in tables, callables and adaptation plans outside the graph.
    for (exports.items) |item| {
        for (@constCast(item.relocations)) |*rel| {
            if (rel.target == .named) continue;
            std.debug.assert(!rel.owns_target_symbol_name);
            const target = remap[@backingInt(rel.target.data_symbol)];
            rel.target = .{ .data_symbol = @fromBackingInt(target) };
            rel.target_symbol_name = exports.items[target].symbol_name;
        }
    }
}

test "issue 15255: recursive descriptor copies fold but a different reachable byte splits the cycle" {
    const allocator = std.testing.allocator;
    var exports = Exports.empty;
    defer {
        for (exports.items) |item| {
            allocator.free(item.symbol_name);
            allocator.free(item.bytes);
            allocator.free(item.relocations);
        }
        exports.deinit(allocator);
    }

    // The same repeating AB spelled AB, ABAB, or unrolled by one A,
    // and an AC whose first node must not fold onto A.
    const content = "ABABABAAC";
    const targets = [_]u32{ 1, 0, 3, 4, 5, 2, 1, 8, 7 };
    var nodes: [content.len]Node = undefined;
    for (&nodes, content, 0..) |*node, byte, index| {
        node.* = .{ .index = @intCast(index), .kind = .descriptor };
        try exports.append(allocator, .{
            .symbol_name = try std.fmt.allocPrint(allocator, "n{d}", .{index}),
            .alignment = 4,
            .bytes = try allocator.dupe(u8, &.{ byte, 0, 0, 0, 0, 0, 0, 0 }),
        });
    }
    for (exports.items, targets) |*item, target| {
        item.relocations = try allocator.dupe(LirProgram.StaticDataRelocation, &.{.{
            .offset = 4,
            .target = .{ .data_symbol = @fromBackingInt(target) },
            .target_symbol_name = exports.items[target].symbol_name,
        }});
    }
    try intern(allocator, &exports, &nodes);
    try std.testing.expectEqual(4, exports.items.len);
    for (exports.items, [_]u32{ 1, 0, 3, 2 }) |item, target| {
        const rel = item.relocations[0];
        try std.testing.expectEqual(target, @backingInt(rel.target.data_symbol));
        try std.testing.expectEqualStrings(exports.items[target].symbol_name, rel.target_symbol_name);
    }
}
