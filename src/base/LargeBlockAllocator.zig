//! Allocator wrapper that owns large blocks itself and recycles them.
//!
//! The general-purpose allocators used by the compiler hand every request of
//! `large_threshold` bytes or more straight to the page allocator and return
//! it to the kernel on free. Compiler data structures grow by doubling and are
//! freed in bulk, so that policy turns each growth step into a fresh mapping,
//! a fault per page while copying into it, and an unmap: the kernel work
//! dominates the copy. This wrapper keeps freed large blocks in size classes
//! and hands them back on the next request of the same class, so a block that
//! has already been faulted in is reused instead of remapped. Classes step by
//! a quarter of each power of two, so rounding a request up to its class adds
//! less than a quarter to it, beyond whole pages.
//!
//! Kept blocks are bounded in total. Past the bound, the block freed longest
//! ago is unmapped first: a pass that has ended leaves blocks in classes that
//! later passes may never request, while the sizes being freed now are the
//! sizes being requested now.
//!
//! Blocks of two megabytes or more ask the kernel for transparent huge pages,
//! which cuts the fault count of a fresh block by a factor of 512 where the
//! kernel honors the advice.
//!
//! Requests below the threshold, and requests with an alignment above the page
//! size, go to the backing allocator unchanged. The backing allocator is a
//! compile-time parameter, so those requests call it directly rather than
//! through an `Allocator` interface.
const std = @import("std");
const builtin = @import("builtin");
const Allocator = std.mem.Allocator;
const Alignment = std.mem.Alignment;
const PageAllocator = std.heap.PageAllocator;
const SmallBlockAllocator = @import("SmallBlockAllocator.zig");

/// Requests of at least this many bytes are owned by this allocator.
/// `SmallBlockAllocator` serves requests of up to 32 KiB from its size
/// classes and maps every larger request directly, so ownership starts just
/// above its largest class.
pub const large_threshold: usize = SmallBlockAllocator.max_small_len + 1;
/// Classes per power of two.
const steps_per_log2 = 4;
/// The power of two just below the smallest large request.
const min_log2: usize = std.math.log2_int(usize, large_threshold - 1);
/// Blocks above twice this power of two, 1 GiB, are mapped and unmapped
/// directly, at their exact length.
const max_log2: usize = 29;
const class_count = (max_log2 - min_log2 + 1) * steps_per_log2;
/// Default bound on the bytes of freed blocks kept for reuse, across every
/// class together. Kept blocks stay resident, so this is memory the process
/// holds without using it. The bound is a measured engineering constant that
/// balances the peak memory of building real programs against the kernel work
/// of mapping blocks again.
pub const default_max_cached_bytes: usize = 16 * 1024 * 1024;
const huge_page_threshold: usize = 2 * 1024 * 1024;

/// The header at the start of each kept block. It links the block into its
/// class, most recently freed first, and into the age order of all kept blocks.
const FreeBlock = struct {
    class: usize,
    class_next: ?*FreeBlock,
    class_prev: ?*FreeBlock,
    newer: ?*FreeBlock,
    older: ?*FreeBlock,
};

/// A wrapper that sends small and over-aligned requests to `backing`.
pub fn LargeBlockAllocator(comptime backing: Allocator) type {
    return struct {
        const Self = @This();

        /// Guards every field below but `max_cached_bytes`.
        mutex: std.atomic.Mutex = .unlocked,
        /// Bound on `cached_bytes`.
        max_cached_bytes: usize = default_max_cached_bytes,
        /// The most recently freed kept block of each class.
        classes: [class_count]?*FreeBlock = @splat(null),
        newest: ?*FreeBlock = null,
        oldest: ?*FreeBlock = null,
        /// Bytes of the kept blocks.
        cached_bytes: usize = 0,

        /// The `Allocator` interface backed by this wrapper.
        pub fn allocator(self: *Self) Allocator {
            return .{ .ptr = self, .vtable = &vtable };
        }

        const vtable: Allocator.VTable = .{
            .alloc = alloc,
            .resize = resize,
            .remap = remap,
            .free = free,
        };

        /// Critical sections here are a few instructions, so spinning is cheaper
        /// than a blocking lock, and it keeps the allocator free of `std.Io`.
        fn lock(self: *Self) void {
            while (!self.mutex.tryLock()) std.atomic.spinLoopHint();
        }

        /// Stop keeping `block`, under the lock.
        fn unlink(self: *Self, block: *FreeBlock) void {
            if (block.class_prev) |prev| prev.class_next = block.class_next else self.classes[block.class] = block.class_next;
            if (block.class_next) |next| next.class_prev = block.class_prev;
            if (block.newer) |newer| newer.older = block.older else self.newest = block.older;
            if (block.older) |older| older.newer = block.newer else self.oldest = block.newer;
            self.cached_bytes -= classCapacity(block.class);
        }

        /// A kept block of `class`, now the caller's.
        fn take(self: *Self, class: usize) ?[*]u8 {
            self.lock();
            defer self.mutex.unlock();
            const block = self.classes[class] orelse return null;
            self.unlink(block);
            return @ptrCast(block);
        }

        /// Keep the freed block at `ptr`, unmapping the oldest kept blocks
        /// that no longer fit under the bound.
        fn keep(self: *Self, ptr: [*]u8, class: usize) void {
            const capacity = classCapacity(class);
            if (capacity > self.max_cached_bytes) return unmapBlock(ptr, capacity);
            const block: *FreeBlock = @ptrCast(@alignCast(ptr));
            // The blocks to unmap, linked by `class_next`, so that the kernel
            // work happens outside the lock.
            var evicted: ?*FreeBlock = null;
            self.lock();
            while (self.cached_bytes + capacity > self.max_cached_bytes) {
                const oldest = self.oldest.?; // the bound holds `capacity`, so bytes past it belong to kept blocks
                self.unlink(oldest);
                oldest.class_next = evicted;
                evicted = oldest;
            }
            block.* = .{
                .class = class,
                .class_next = self.classes[class],
                .class_prev = null,
                .newer = null,
                .older = self.newest,
            };
            if (block.class_next) |next| next.class_prev = block;
            if (block.older) |older| older.newer = block else self.oldest = block;
            self.classes[class] = block;
            self.newest = block;
            self.cached_bytes += capacity;
            self.mutex.unlock();
            while (evicted) |stale| {
                evicted = stale.class_next;
                unmapBlock(@ptrCast(stale), classCapacity(stale.class));
            }
        }

        fn alloc(ctx: *anyopaque, len: usize, alignment: Alignment, ret_addr: usize) ?[*]u8 {
            const self: *Self = @ptrCast(@alignCast(ctx));
            if (!isLarge(len, alignment)) return backing.rawAlloc(len, alignment, ret_addr);
            const class = classOf(len) orelse return mapBlock(len);
            return self.take(class) orelse mapBlock(classCapacity(class));
        }

        /// Growth and shrinkage stay in place while the class, and therefore the
        /// mapped capacity that `free` will derive from the length, is unchanged.
        fn resize(_: *anyopaque, memory: []u8, alignment: Alignment, new_len: usize, ret_addr: usize) bool {
            const old_large = isLarge(memory.len, alignment);
            const new_large = isLarge(new_len, alignment);
            if (!old_large and !new_large) return backing.rawResize(memory, alignment, new_len, ret_addr);
            if (!old_large or !new_large) return false;
            const old_class = classOf(memory.len) orelse return new_len <= memory.len and classOf(new_len) == null;
            return classOf(new_len) == old_class;
        }

        fn remap(ctx: *anyopaque, memory: []u8, alignment: Alignment, new_len: usize, ret_addr: usize) ?[*]u8 {
            const self: *Self = @ptrCast(@alignCast(ctx));
            const old_large = isLarge(memory.len, alignment);
            const new_large = isLarge(new_len, alignment);
            if (!old_large and !new_large) return backing.rawRemap(memory, alignment, new_len, ret_addr);
            if (!old_large or !new_large) return null;
            if (resize(ctx, memory, alignment, new_len, ret_addr)) return memory.ptr;
            const old_class = classOf(memory.len) orelse return null;
            const new_class = classOf(new_len) orelse return null;
            // Growing into a class with a kept block copies into already-faulted
            // pages; otherwise the kernel moves the mapping without copying.
            if (self.take(new_class)) |dst| {
                const copied = @min(memory.len, new_len);
                @memcpy(dst[0..copied], memory.ptr[0..copied]);
                self.keep(memory.ptr, old_class);
                return dst;
            }
            const old_aligned: []align(std.heap.page_size_min) u8 = @alignCast(memory.ptr[0..classCapacity(old_class)]);
            const moved = PageAllocator.realloc(old_aligned, alignment, classCapacity(new_class), true) orelse return null;
            if (builtin.os.tag == .linux and classCapacity(new_class) >= huge_page_threshold) {
                std.posix.madvise(@alignCast(moved), classCapacity(new_class), std.os.linux.MADV.HUGEPAGE) catch {};
            }
            return moved;
        }

        fn free(ctx: *anyopaque, memory: []u8, alignment: Alignment, ret_addr: usize) void {
            const self: *Self = @ptrCast(@alignCast(ctx));
            if (!isLarge(memory.len, alignment)) return backing.rawFree(memory, alignment, ret_addr);
            const class = classOf(memory.len) orelse return unmapBlock(memory.ptr, memory.len);
            self.keep(memory.ptr, class);
        }
    };
}

/// The class of a large request, or null above the largest class.
fn classOf(len: usize) ?usize {
    std.debug.assert(len >= large_threshold);
    const log2: usize = std.math.log2_int(usize, len - 1);
    if (log2 > max_log2) return null;
    const floor = powerOfTwo(log2);
    const step = floor / steps_per_log2;
    // Every capacity is a whole number of pages, so on a target whose pages
    // are larger than a step, the smallest powers of two use fewer classes.
    const capacity = std.mem.alignForward(usize, len, @max(step, std.heap.pageSize()));
    return (log2 - min_log2) * steps_per_log2 + (capacity - floor) / step - 1;
}

fn classCapacity(class: usize) usize {
    std.debug.assert(class < class_count);
    const floor = powerOfTwo(min_log2 + class / steps_per_log2);
    return floor + (class % steps_per_log2 + 1) * (floor / steps_per_log2);
}

fn powerOfTwo(log2: usize) usize {
    const shift: std.math.Log2Int(usize) = @intCast(log2);
    return @as(usize, 1) << shift;
}

fn isLarge(len: usize, alignment: Alignment) bool {
    return len >= large_threshold and alignment.toByteUnits() <= std.heap.pageSize();
}

fn mapBlock(capacity: usize) ?[*]u8 {
    const ptr = PageAllocator.map(capacity, .fromByteUnits(std.heap.pageSize())) orelse return null;
    if (builtin.os.tag == .linux and capacity >= huge_page_threshold) {
        const aligned: [*]align(std.heap.page_size_min) u8 = @alignCast(ptr);
        std.posix.madvise(aligned, capacity, std.os.linux.MADV.HUGEPAGE) catch {};
    }
    return ptr;
}

fn unmapBlock(ptr: [*]u8, capacity: usize) void {
    const aligned: [*]align(std.heap.page_size_min) u8 = @alignCast(ptr);
    PageAllocator.unmap(aligned[0..capacity]);
}

test "large blocks are recycled through their size class" {
    var wrapper: LargeBlockAllocator(std.testing.allocator) = .{};
    const a = wrapper.allocator();
    const first = try a.alloc(u8, large_threshold + 1);
    first[0] = 7;
    const first_ptr = first.ptr;
    a.free(first);
    const second = try a.alloc(u8, large_threshold);
    defer a.free(second);
    try std.testing.expectEqual(first_ptr, second.ptr);
    const third = try a.alloc(u8, large_threshold * 3);
    defer a.free(third);
    try std.testing.expect(third.ptr != second.ptr);
}

test "resize stays in place within a class and refuses class changes" {
    var wrapper: LargeBlockAllocator(std.testing.allocator) = .{};
    const a = wrapper.allocator();
    const class_capacity = classCapacity(classOf(large_threshold).?);
    var block = try a.alloc(u8, large_threshold);
    defer a.free(block);
    try std.testing.expect(a.resize(block, class_capacity));
    block.len = class_capacity;
    try std.testing.expect(!a.resize(block, class_capacity + 1));
    try std.testing.expect(!a.resize(block, large_threshold - 1));
}

test "remap grows across classes and preserves contents" {
    var wrapper: LargeBlockAllocator(std.testing.allocator) = .{};
    const a = wrapper.allocator();
    var list = std.ArrayList(u64).empty;
    defer list.deinit(a);
    var i: u64 = 0;
    while (i < 1_000_000) : (i += 1) try list.append(a, i);
    i = 0;
    while (i < 1_000_000) : (i += 100_003) try std.testing.expectEqual(i, list.items[@intCast(i)]);
    list.clearAndFree(a);
    try std.testing.expectEqual(@as(usize, 0), list.capacity);
}

test "small requests pass through to the backing allocator" {
    var wrapper: LargeBlockAllocator(std.testing.allocator) = .{};
    const a = wrapper.allocator();
    const small = try a.alloc(u8, 100);
    const grown = try a.realloc(small, 200);
    a.free(grown);
    const back = try a.alloc(u8, 100);
    a.free(back);
}

test "a class holds its requests, wastes under a step beyond whole pages, and has whole pages" {
    var len: usize = large_threshold;
    while (len < 64 * 1024 * 1024) : (len += len / 7) {
        const capacity = classCapacity(classOf(len).?);
        try std.testing.expect(capacity >= len);
        try std.testing.expect(capacity - len < @max(len / steps_per_log2, std.heap.pageSize()));
        try std.testing.expect(std.mem.isAligned(capacity, std.heap.pageSize()));
        try std.testing.expectEqual(classOf(len), classOf(capacity));
    }
    const largest = classCapacity(class_count - 1);
    try std.testing.expectEqual(@as(?usize, class_count - 1), classOf(largest));
    try std.testing.expectEqual(@as(?usize, null), classOf(largest + 1));
}

test "past the total bound the block freed longest ago is unmapped" {
    var wrapper: LargeBlockAllocator(std.testing.allocator) = .{};
    const small_class = classCapacity(classOf(large_threshold).?);
    const other_len = small_class * 2;
    const other_class = classCapacity(classOf(other_len).?);
    wrapper.max_cached_bytes = small_class + other_class;
    const a = wrapper.allocator();
    const oldest = try a.alloc(u8, large_threshold);
    const other = try a.alloc(u8, other_len);
    const newest = try a.alloc(u8, large_threshold);
    const over_bound = try a.alloc(u8, wrapper.max_cached_bytes + 1);
    const other_ptr = other.ptr;
    const newest_ptr = newest.ptr;
    a.free(oldest);
    a.free(other);
    try std.testing.expectEqual(small_class + other_class, wrapper.cached_bytes);
    a.free(newest);
    try std.testing.expectEqual(small_class + other_class, wrapper.cached_bytes);
    // A block larger than the bound is unmapped and displaces nothing.
    a.free(over_bound);
    try std.testing.expectEqual(small_class + other_class, wrapper.cached_bytes);
    const reused_other = try a.alloc(u8, other_len);
    defer a.free(reused_other);
    const reused_newest = try a.alloc(u8, large_threshold);
    defer a.free(reused_newest);
    try std.testing.expectEqual(other_ptr, reused_other.ptr);
    try std.testing.expectEqual(newest_ptr, reused_newest.ptr);
    try std.testing.expectEqual(@as(usize, 0), wrapper.cached_bytes);
    try std.testing.expect(wrapper.oldest == null and wrapper.newest == null);
}
