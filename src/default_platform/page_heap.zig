//! The heap of the default platform runtimes that link no C library (Linux,
//! FreeBSD and NetBSD).
//!
//! All memory comes from page mappings. A Linux program break cannot be used
//! instead: the kernel does not promise that it can grow, and under QEMU user
//! emulation another mapping can sit right after it.
//!
//! A block is a power-of-two slot, and each slot size keeps a free list, so a
//! freed slot is reused without a system call. Slots smaller than `chunk_size`
//! are carved out of mapped chunks of that size, and larger slots are mapped
//! one at a time. Pages of a slot that the program never touches take no
//! memory. Chunks are page-aligned and every slot sits at a multiple of its own
//! size within its chunk, so a slot is aligned to its size up to the page size.
//!
//! The runtimes are single-threaded, so the heap is not synchronized.

const std = @import("std");
const raw_pages = @import("raw_pages");
const runtime_shared = @import("runtime_shared.zig");

/// Every allocation is preceded by two words: the distance back to the start of
/// its slot, and the number of bytes used from there.
const Header = extern struct {
    prefix: usize,
    raw_len: usize,
};

const chunk_shift = 16;
const chunk_size: usize = 1 << chunk_shift;
/// The smallest slot has room for a header.
const min_slot_shift = std.math.log2_int_ceil(usize, @sizeOf(Header));
/// A slot of any larger power of two would not fit in the address space.
const max_slot_shift = @bitSizeOf(usize) - 1;
const slot_class_count = max_slot_shift - min_slot_shift + 1;
const chunk_class_count = chunk_shift - min_slot_shift;

var free_lists: [slot_class_count]?*FreeSlot = @splat(null);
var chunk_next: [chunk_class_count]usize = @splat(0);
var chunk_end: [chunk_class_count]usize = @splat(0);

const FreeSlot = struct { next: ?*FreeSlot };

/// Allocate `length` bytes, or return null when there is no memory for them.
/// `alignment` is a power of two no larger than the page size.
pub fn alloc(length: usize, alignment: usize) ?[*]u8 {
    const byte_alignment = runtime_shared.normalizedAlignment(alignment);
    const prefix = runtime_shared.alignForward(@sizeOf(Header), byte_alignment);
    // A length whose header prefix overflows `usize` cannot be allocated.
    const raw_len = std.math.add(usize, prefix, length) catch return null;
    // The slot is at least as large as `prefix`, which is a multiple of the
    // alignment, so the slot is aligned enough.
    const slot = allocSlot(slotClass(raw_len) orelse return null) orelse return null;
    const user = slot + prefix;
    header(user).* = .{ .prefix = prefix, .raw_len = raw_len };
    return user;
}

/// Resize an allocation, moving it when its slot is not the right size for the
/// new length. Returns null, leaving the allocation as it was, when there is no
/// memory for the new length.
pub fn realloc(old_user: [*]u8, new_length: usize, alignment: usize) ?[*]u8 {
    const old = header(old_user).*;
    const new_raw_len = std.math.add(usize, old.prefix, new_length) catch return null;
    if (slotClass(new_raw_len) == slotClass(old.raw_len)) {
        header(old_user).raw_len = new_raw_len;
        return old_user;
    }

    const new_user = alloc(new_length, alignment) orelse return null;
    const copy_len = @min(old.raw_len - old.prefix, new_length);
    @memcpy(new_user[0..copy_len], old_user[0..copy_len]);
    free(old_user);
    return new_user;
}

/// Free an allocation.
pub fn free(user: [*]u8) void {
    const freed = header(user).*;
    const class = slotClass(freed.raw_len) orelse unreachable; // alloc and realloc only record lengths that have a class
    const slot: *FreeSlot = @ptrCast(@alignCast(user - freed.prefix));
    slot.next = free_lists[class];
    free_lists[class] = slot;
}

fn header(user: [*]u8) *Header {
    return @ptrCast(@alignCast(user - @sizeOf(Header)));
}

/// The class of the smallest slot that holds `raw_len` bytes, or null when no
/// power of two that fits in a `usize` does.
fn slotClass(raw_len: usize) ?usize {
    const shift: usize = std.math.log2_int_ceil(usize, raw_len);
    if (shift > max_slot_shift) return null;
    return @max(shift, min_slot_shift) - min_slot_shift;
}

fn allocSlot(class: usize) ?[*]u8 {
    if (free_lists[class]) |slot| {
        free_lists[class] = slot.next;
        return @ptrCast(slot);
    }
    const slot_size = @as(usize, 1) << @intCast(class + min_slot_shift);
    if (class >= chunk_class_count) return raw_pages.map(slot_size);

    if (chunk_next[class] == chunk_end[class]) {
        const chunk = raw_pages.map(chunk_size) orelse return null;
        chunk_next[class] = @intFromPtr(chunk);
        chunk_end[class] = @intFromPtr(chunk) + chunk_size;
    }
    const slot: [*]u8 = @ptrFromInt(chunk_next[class]);
    chunk_next[class] += slot_size;
    return slot;
}
