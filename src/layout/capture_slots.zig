//! Decides which slots of a function value's capture record are boxed.
//!
//! A function value stores its captures inline, so functions that each capture
//! the previous one twice would double in size at every step. Doing that takes
//! a value that holds two copies of one large part, so a capture slot holding
//! functions (`graph.Field.captures_function`) is boxed when its value does,
//! which keeps a function's size proportional to the functions it is built
//! from. A chain in which each function captures the previous one once, such
//! as an iterator's adapters, repeats no large part and stays inline at any
//! depth.
//!
//! A value's parts are the structs and tag unions it stores inside itself.
//! It holds two copies of a part when one struct reaches that part through two
//! of its fields. Two variants of one tag union never exist at once, so a part
//! that several variants hold is held once.

const std = @import("std");
const digest_mod = @import("digest.zig");
const layout_mod = @import("layout.zig");
const Store = @import("store.zig").Store;

const Allocator = std.mem.Allocator;
const Idx = layout_mod.Idx;

/// The size above which a part is large, on a target with 8-byte pointers.
/// Every target uses that size, so a value has the same boxes on the
/// compiler's host as in the program it builds.
///
/// A copy of a part costs its bytes and a refcount update for each refcounted
/// pointer in it, and optimized code often removes the bytes but not the
/// updates, so a part with few bytes and many pointers is large too.
const large_part_size = 1024;
/// The number of refcounted pointers above which a part is large.
const large_part_pointers = 8;

/// The size, on a target with 8-byte pointers, of the smallest value that can
/// hold two large parts: ones that are nothing but pointers. Every value this
/// big stores its parts inside itself.
const smallest_repeating_size = 2 * (large_part_pointers + 1) * 8;

/// What the rule needs to know about each layout, computed once per layout.
/// It holds for the committed layouts of one graph commit.
pub const CaptureSlots = struct {
    allocator: Allocator,
    parts: std.AutoHashMapUnmanaged(Idx, Part) = .empty,

    const Part = struct {
        /// The most refcounted pointers one value stores inside itself.
        pointers: u32,
        /// Whether a value holds two copies of one large part.
        repeats: bool,
        large: bool,
    };

    pub fn init(allocator: Allocator) CaptureSlots {
        return .{ .allocator = allocator };
    }

    pub fn deinit(self: *CaptureSlots) void {
        self.parts.deinit(self.allocator);
    }

    /// Whether a capture slot holding a value of layout `value`, which stores
    /// a function's captures, is boxed.
    pub fn boxes(self: *CaptureSlots, store: *const Store, value: Idx) Allocator.Error!bool {
        if (store.sizeAt(store.getLayout(value), .u64) < smallest_repeating_size) return false;
        if (self.parts.get(value)) |part| return part.repeats;

        // Each layout is computed after the ones it stores inside itself.
        var pending: std.ArrayList(Idx) = .empty;
        defer pending.deinit(self.allocator);
        try pending.append(self.allocator, value);
        while (pending.getLastOrNull()) |idx| {
            const pending_count = pending.items.len;
            var children = digest_mod.Digests.Children.init(store, idx);
            while (children.next()) |child| {
                if (storesParts(store, child) and !self.parts.contains(child)) try pending.append(self.allocator, child);
            }
            if (pending.items.len > pending_count) continue;
            _ = pending.pop();
            try self.parts.put(self.allocator, idx, try self.computePart(store, idx));
        }
        return self.parts.get(value).?.repeats;
    }

    /// Whether a value of this layout stores other values inside itself.
    fn storesParts(store: *const Store, idx: Idx) bool {
        return switch (store.getLayout(idx).tag) {
            .struct_, .tag_union, .closure => true,
            .scalar, .box, .box_of_zst, .list, .list_of_zst, .erased_callable, .ptr, .zst, .hole, .dynamic => false,
        };
    }

    fn computePart(self: *CaptureSlots, store: *const Store, idx: Idx) Allocator.Error!Part {
        const layout = store.getLayout(idx);
        const holds_one_child = layout.tag == .tag_union;
        var pointers: u32 = 0;
        var repeats = false;
        var large_children: u32 = 0;
        var children = digest_mod.Digests.Children.init(store, idx);
        while (children.next()) |child| {
            const child_pointers = if (self.parts.get(child)) |part| blk: {
                repeats = repeats or part.repeats;
                large_children += @intFromBool(part.large);
                break :blk part.pointers;
            } else @intFromBool(store.layoutContainsRefcounted(store.getLayout(child)));
            pointers = if (holds_one_child) @max(pointers, child_pointers) else pointers +| child_pointers;
        }
        if (!repeats and !holds_one_child and large_children > 1) repeats = try self.childrenShareLargePart(store, idx);
        return .{
            .pointers = pointers,
            .repeats = repeats,
            .large = pointers > large_part_pointers or store.sizeAt(layout, .u64) > large_part_size,
        };
    }

    /// Whether two children of `parent` hold the same large part. A part's
    /// own parts are never larger than it, so only large parts are followed.
    fn childrenShareLargePart(self: *CaptureSlots, store: *const Store, parent: Idx) Allocator.Error!bool {
        // The child that each large part was first found in.
        var holders: std.AutoHashMapUnmanaged(Idx, usize) = .empty;
        defer holders.deinit(self.allocator);
        var pending: std.ArrayList(Idx) = .empty;
        defer pending.deinit(self.allocator);
        var children = digest_mod.Digests.Children.init(store, parent);
        var position: usize = 0;
        while (children.next()) |child| : (position += 1) {
            try pending.append(self.allocator, child);
            while (pending.pop()) |idx| {
                const part = self.parts.get(idx) orelse continue;
                if (!part.large) continue;
                const holder = try holders.getOrPut(self.allocator, idx);
                if (holder.found_existing) {
                    if (holder.value_ptr.* != position) return true;
                    continue;
                }
                holder.value_ptr.* = position;
                var parts = digest_mod.Digests.Children.init(store, idx);
                while (parts.next()) |part_idx| try pending.append(self.allocator, part_idx);
            }
        }
        return false;
    }
};
