//! Runs the allocation helpers of generated Zig glue at and past the size of
//! the largest collection Roc supports. The CLI runner builds this root
//! against a generated file (as `abi`) and runs it once per case, because a
//! helper that refuses a size never returns.
//!
//! The host's `env` is neither a `RocEnv` nor aligned like a pointer. Only the
//! host gives `RocHost.env` a meaning, so no helper may read through it.

const std = @import("std");
const abi = @import("abi");

/// A helper traps when `roc_crashed` returns. On targets where that trap is an
/// illegal instruction, Zig's crash handler would catch it and print a stack
/// trace of absolute paths, which the CLI runner rejects in any output. Without
/// the handler the trap just ends the process.
pub const std_options: std.Options = .{ .enable_segfault_handler = false };

const max_size: usize = std.math.maxInt(isize);

/// `RocList(T)` keeps an element count and a refcount before its elements.
const list_header_size = 2 * @sizeOf(usize);

const Case = enum {
    /// Ordinary sizes allocate.
    ordinary,
    /// The largest list is requested in full, not refused.
    list_at_limit,
    /// One element more than fits, which does not wrap a `usize`.
    list_over_limit,
    /// An element count whose byte size wraps a `usize` to a small number.
    list_bytes_wrap,
    /// Elements without bytes are still limited by their count.
    list_zero_sized,
    str_over_limit,
    box_over_limit,
    box_wrap,
    erased_callable_over_limit,
    erased_callable_wrap,
    /// `roc_crashed` returns, and the helper must not allocate anyway.
    crashed_returns,
};

var case: Case = undefined;
var memory: [256]u8 align(16) = undefined;
var env_bytes: [64]u8 align(16) = @splat(0xAA);

fn finish(ok: bool, what: []const u8, size: usize) noreturn {
    std.debug.print("{s} {s}: {s} ({d} bytes)\n", .{ if (ok) "PASS" else "FAIL", @tagName(case), what, size });
    std.process.exit(if (ok) 0 else 1);
}

fn rocAlloc(_: *abi.RocHost, size: usize, _: usize) callconv(.c) *anyopaque {
    switch (case) {
        .ordinary => if (size <= memory.len) return &memory,
        .list_at_limit => finish(size == max_size / 8 * 8 + list_header_size, "requested", size),
        .list_over_limit,
        .list_bytes_wrap,
        .list_zero_sized,
        .str_over_limit,
        .box_over_limit,
        .box_wrap,
        .erased_callable_over_limit,
        .erased_callable_wrap,
        .crashed_returns,
        => {},
    }
    finish(false, "allocated", size);
}

fn rocDealloc(_: *abi.RocHost, _: *anyopaque, _: usize) callconv(.c) void {}

fn rocRealloc(_: *abi.RocHost, _: *anyopaque, size: usize, _: usize) callconv(.c) *anyopaque {
    finish(false, "reallocated", size);
}

fn rocMessage(_: *abi.RocHost, _: [*]const u8, _: usize) callconv(.c) void {}

fn rocCrashed(_: *abi.RocHost, bytes: [*]const u8, len: usize) callconv(.c) void {
    if (case == .crashed_returns) {
        std.debug.print("crash reported\n", .{});
        return;
    }
    const refused = std.mem.startsWith(u8, bytes[0..len], "Attempted to allocate");
    finish(refused and case != .ordinary and case != .list_at_limit, bytes[0..len], 0);
}

fn erasedCallable(_: *abi.RocHost, _: ?[*]u8, _: ?[*]const u8, _: ?[*]u8, _: ?[*]u8, _: *?*const anyopaque) callconv(.c) void {}

/// A slice that claims `len` bytes. The helpers must refuse it unread.
fn claimedSlice(len: usize) []const u8 {
    const ptr: [*]const u8 = &memory;
    return ptr[0..len];
}

fn ordinary(host: *abi.RocHost) void {
    const list = abi.RocList(u64).allocate(3, host);
    if (list.length != 3 or list.capacity_or_alloc_ptr != 6) finish(false, "wrong list header", 0);

    const text = "a string too long to be stored inline";
    const str = abi.RocStr.fromSlice(text, host);
    if (!std.mem.eql(u8, str.asSlice(), text)) finish(false, "wrong string bytes", 0);

    _ = abi.allocateBox(8, 8, false, host);
    _ = abi.rocErasedCallableAllocate(host, &erasedCallable, null, 16);
    finish(true, "allocated", 0);
}

/// Run the case named by the only argument.
pub fn main(init: std.process.Init) std.process.Args.ToSliceError!void {
    const args = try init.minimal.args.toSlice(init.arena.allocator());
    case = std.meta.stringToEnum(Case, args[1]).?;

    var host: abi.RocHost = .{
        .env = &env_bytes[1],
        .roc_alloc = &rocAlloc,
        .roc_dealloc = &rocDealloc,
        .roc_realloc = &rocRealloc,
        .roc_dbg = &rocMessage,
        .roc_expect_failed = &rocMessage,
        .roc_crashed = &rocCrashed,
    };

    switch (case) {
        .ordinary => ordinary(&host),
        .list_at_limit => _ = abi.RocList(u64).allocate(max_size / 8, &host),
        .list_over_limit, .crashed_returns => _ = abi.RocList(u64).allocate(max_size / 8 + 1, &host),
        .list_bytes_wrap => _ = abi.RocList(u64).allocate(std.math.maxInt(usize) / 8 + 3, &host),
        .list_zero_sized => _ = abi.RocList(void).allocate(max_size + 1, &host),
        .str_over_limit => _ = abi.RocStr.fromSlice(claimedSlice(max_size + 1), &host),
        .box_over_limit => _ = abi.allocateBox(max_size + 1, 8, false, &host),
        .box_wrap => _ = abi.allocateBox(std.math.maxInt(usize) - 3, 8, false, &host),
        .erased_callable_over_limit => _ = abi.rocErasedCallableAllocate(&host, &erasedCallable, null, max_size + 1),
        .erased_callable_wrap => _ = abi.rocErasedCallableAllocate(&host, &erasedCallable, null, std.math.maxInt(usize) - 40),
    }
    finish(false, "helper returned", 0);
}
