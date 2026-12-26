//! A guard-page auditing allocator for the macOS default platform runtime
//! (`c_runtime.zig`), selected when the compiler is built with
//! `-Daudit-allocator`. It trades speed and address space for making heap
//! misuse in a compiled Roc program visible.
//!
//! Every allocation is its own run of pages inside one reservation of
//! inaccessible address space, ending against a page that stays inaccessible.
//! The user bytes are placed as far toward that page as the alignment allows.
//! An address is never handed out twice.
//!
//! What it reports:
//!
//!   * A read or write from the first page boundary past the allocation up to
//!     the next allocation faults. That boundary is the first byte past the end
//!     when the length is a multiple of the alignment (taken as at least 8, and
//!     at most a page).
//!   * A write into the bytes between the end of the allocation and that page
//!     boundary (fewer than the alignment) is found when the allocation is
//!     freed or reallocated, and the process exits with status 134.
//!   * A read or write after the allocation is freed faults, as does a second
//!     free.
//!
//! What it does not report: a read of the bytes before the page boundary, a
//! read before the start of the allocation, and an access so far past the end
//! that it lands in another live allocation.
//!
//! A write before the start is not caught when it happens. The allocation's
//! header sits immediately before the user bytes; if the write changes it, the
//! process exits with status 134 when the allocation is freed or reallocated.
//! The message for that, "allocation header overwritten", is also what freeing
//! or reallocating a pointer this allocator did not return gives, such as one
//! into the middle of an allocation.
//!
//! Fresh allocations are filled with a byte chosen from the process id, so a
//! read of memory the program never wrote gives a value that is neither zero
//! nor stable between runs.
//!
//! What it costs: every live allocation occupies at least one page of memory,
//! and every allocation the process has ever made leaves an entry in the
//! kernel's map of the address space, which the kernel frees only when the
//! process exits. It suits test programs, not long-running ones.
//!
//! The runtime it serves is single-threaded, and so is this allocator.

const std = @import("std");
const builtin = @import("builtin");
const runtime_shared = @import("runtime_shared.zig");
const normalizedAlignment = runtime_shared.normalizedAlignment;
const alignForward = runtime_shared.alignForward;

/// Whether the allocator exists for this target. `c_runtime.zig` is also the
/// runtime for Windows and OpenBSD programs, which keep the ordinary allocator.
pub const supported = builtin.os.tag.isDarwin();

const posix = struct {
    extern fn mmap(addr: ?*anyopaque, length: usize, prot: c_int, flags: c_int, fd: c_int, offset: i64) ?*anyopaque;
    extern fn mprotect(addr: *anyopaque, length: usize, prot: c_int) c_int;
    extern fn getpagesize() c_int;
    extern fn getpid() c_int;
    extern fn write(fd: c_int, buf: [*]const u8, len: usize) isize;
    extern fn _exit(code: c_int) noreturn;

    // Darwin's values (`sys/mman.h`).
    const PROT_NONE: c_int = 0x0;
    const PROT_READ: c_int = 0x1;
    const PROT_WRITE: c_int = 0x2;
    const MAP_PRIVATE: c_int = 0x2;
    const MAP_FIXED: c_int = 0x10;
    const MAP_ANON: c_int = 0x1000;
    const MAP_FAILED: usize = ~@as(usize, 0);
};

/// Address space reserved for the life of the process. Each allocation takes
/// at least two pages of it and gives none back. The process is stopped when
/// it is used up, though the kernel's memory for map entries is likely to run
/// out first.
const reservation_size: usize = 1 << 44;

var reservation_start: usize = 0;
var reservation_next: usize = 0;
var page_size: usize = 0;
var junk_byte: u8 = 0;

/// Fills the bytes between the end of an allocation and its inaccessible page.
const canary_byte: u8 = 0xA5;

/// Stored immediately before the user pointer, which is not at a fixed offset
/// from the first accessible page.
const AuditHeader = extern struct {
    accessible_start: usize,
    accessible_size: usize,
    user_len: usize,
    canary_len: usize,
};

/// Whether `address` is in the allocator's reservation, so that a fault there
/// is a heap fault whatever else it is near.
pub fn ownsAddress(address: usize) bool {
    return reservation_start != 0 and address -% reservation_start < reservation_size;
}

fn headerOf(user: [*]u8) *AuditHeader {
    return @ptrCast(@alignCast(user - @sizeOf(AuditHeader)));
}

/// The header of a live allocation. Reading it faults if the allocation was
/// already freed, and the process is stopped if the header does not describe
/// the pages around `user`. That is what a write before the start of the
/// allocation leaves behind, and what a pointer this allocator did not return
/// has before it.
fn checkedHeader(user: [*]u8) AuditHeader {
    const header = headerOf(user).*;
    const user_addr = @intFromPtr(user);
    const accessible_end = header.accessible_start +% header.accessible_size;
    const consistent = ownsAddress(header.accessible_start) and
        header.accessible_start % page_size == 0 and
        header.accessible_start <= user_addr - @sizeOf(AuditHeader) and
        accessible_end == user_addr +% header.user_len +% header.canary_len and
        accessible_end <= reservation_next;
    if (!consistent) fail("audit allocator: allocation header overwritten\n");
    return header;
}

/// The status a shell reports for an aborted process.
fn fail(message: []const u8) noreturn {
    _ = posix.write(2, message.ptr, message.len);
    posix._exit(134);
}

fn reserve() void {
    const raw = posix.mmap(null, reservation_size, posix.PROT_NONE, posix.MAP_PRIVATE | posix.MAP_ANON, -1, 0);
    if (@intFromPtr(raw) == posix.MAP_FAILED or raw == null) {
        fail("audit allocator: could not reserve address space\n");
    }
    reservation_start = @intFromPtr(raw);
    reservation_next = reservation_start;
    page_size = @intCast(posix.getpagesize());

    const pid: u32 = @bitCast(posix.getpid());
    const mixed: u8 = @truncate((pid *% 2654435761) >> 24);
    junk_byte = if (mixed == 0 or mixed == canary_byte) 0x3C else mixed;
}

/// `roc_alloc`: a junk-filled allocation that ends against an inaccessible
/// page.
pub fn rocAlloc(length: usize, alignment: usize) callconv(.c) *anyopaque {
    if (reservation_start == 0) reserve();
    const byte_alignment = @max(normalizedAlignment(alignment), @alignOf(AuditHeader));

    // An upper bound on the addresses this allocation takes: the header, the
    // alignment, rounding up to a page, and the inaccessible page.
    const overhead = std.math.add(usize, byte_alignment, @sizeOf(AuditHeader) + 2 * page_size) catch fail("audit allocator: allocation too large\n");
    const needed = std.math.add(usize, length, overhead) catch fail("audit allocator: allocation too large\n");
    const block_start = reservation_next;
    if (needed > reservation_start + reservation_size - block_start) {
        fail("audit allocator: reserved address space is used up\n");
    }

    // The accessible pages end at the first page boundary that leaves room for
    // the header and aligned user bytes, and the user bytes start at the last
    // aligned address that still fits before that boundary.
    const first_user_addr = alignForward(block_start + @sizeOf(AuditHeader), byte_alignment);
    const accessible_end = alignForward(first_user_addr + length, page_size);
    const user_addr = (accessible_end - length) & ~(byte_alignment - 1);
    const accessible_start = (user_addr - @sizeOf(AuditHeader)) & ~(page_size - 1);
    const accessible_size = accessible_end - accessible_start;
    reservation_next = accessible_end + page_size;
    if (posix.mprotect(@ptrFromInt(accessible_start), accessible_size, posix.PROT_READ | posix.PROT_WRITE) != 0) {
        fail("audit allocator: out of memory\n");
    }

    const user: [*]u8 = @ptrFromInt(user_addr);
    const canary_len = accessible_end - (user_addr + length);

    headerOf(user).* = .{
        .accessible_start = accessible_start,
        .accessible_size = accessible_size,
        .user_len = length,
        .canary_len = canary_len,
    };
    @memset(user[0..length], junk_byte);
    @memset(user[length..][0..canary_len], canary_byte);

    return @ptrCast(user);
}

/// `roc_realloc`: always moves, so the old allocation is checked and released.
pub fn rocRealloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    const old_user: [*]u8 = @ptrCast(ptr);
    const copy_len = @min(checkedHeader(old_user).user_len, new_length);

    const new_user: [*]u8 = @ptrCast(rocAlloc(new_length, alignment));
    @memcpy(new_user[0..copy_len], old_user[0..copy_len]);

    rocDealloc(ptr, alignment);
    return @ptrCast(new_user);
}

/// `roc_dealloc`: stops the process if the canary was overwritten, then makes
/// the allocation inaccessible for good.
pub fn rocDealloc(ptr: *anyopaque, _: usize) callconv(.c) void {
    const user: [*]u8 = @ptrCast(ptr);
    const header = checkedHeader(user);

    for (user[header.user_len..][0..header.canary_len]) |byte| {
        if (byte != canary_byte) fail("audit allocator: write past the end of an allocation\n");
    }

    // Mapping over the pages gives their memory back and keeps the addresses
    // reserved.
    const released = posix.mmap(@ptrFromInt(header.accessible_start), header.accessible_size, posix.PROT_NONE, posix.MAP_PRIVATE | posix.MAP_ANON | posix.MAP_FIXED, -1, 0);
    if (@intFromPtr(released) != header.accessible_start) {
        fail("audit allocator: could not release an allocation\n");
    }
}
