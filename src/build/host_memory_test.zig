//! Tests of `host_memory.zig`. MiniCI and the test harness both import that
//! file, and each test is reported by one suite only, so the build helper suite
//! alone collects them from here.

const std = @import("std");
const builtin = @import("builtin");
const host_memory = @import("host_memory.zig");
const mib = host_memory.mib;
const gib = host_memory.gib;

test "parseMeminfo reads the total, available, and free swap sizes" {
    const parsed = host_memory.parseMeminfo(
        \\MemTotal:       32650980 kB
        \\MemFree:          123456 kB
        \\MemAvailable:  16384000 kB
        \\SwapTotal:       8388608 kB
        \\SwapFree:        4194304 kB
        \\
    ) orelse return error.Unparsed;
    try std.testing.expectEqual(@as(u64, 32650980 * 1024), parsed.total_bytes);
    try std.testing.expectEqual(@as(u64, 16384000 * 1024), parsed.available_bytes);
    try std.testing.expectEqual(@as(?u64, 4194304 * 1024), parsed.free_swap_bytes);

    try std.testing.expectEqual(null, host_memory.parseMeminfo("MemTotal: 5 kB\n"));
    try std.testing.expectEqual(null, host_memory.parseMeminfo("MemTotal: 5 kB\nMemAvailable: unknown kB\n"));
    try std.testing.expectEqual(null, host_memory.parseMeminfo("MemTotal: 5 kB\nMemAvailable: 5 MB\n"));
}

test "workersThatFit leaves the reserve free and always runs one worker" {
    // Four CPUs of a 16 GiB host with 2 GiB reserved.
    try std.testing.expectEqual(4, host_memory.workersThatFit(15 * gib, 2 * gib, 1 * gib, 4));
    try std.testing.expectEqual(2, host_memory.workersThatFit(15 * gib, 2 * gib, 6 * gib, 4));
    try std.testing.expectEqual(1, host_memory.workersThatFit(15 * gib, 2 * gib, 20 * gib, 4));
    try std.testing.expectEqual(1, host_memory.workersThatFit(1 * gib, 2 * gib, 1 * gib, 4));
}

test "the host states its memory on every host CI runs" {
    if (builtin.os.tag != .linux and builtin.os.tag != .macos and builtin.os.tag != .windows) return error.SkipZigTest;
    const memory = host_memory.host() orelse return error.NoHostMemory;
    try std.testing.expect(memory.total_bytes >= memory.available_bytes);
    try std.testing.expect(memory.available_bytes > 0);
}

test "a process tree's largest resident size covers this process" {
    if (builtin.os.tag != .linux and builtin.os.tag != .macos) return error.SkipZigTest;
    const held = try std.testing.allocator.alloc(u8, 64 * mib);
    defer std.testing.allocator.free(held);
    @memset(held, 1);
    const pid = if (comptime builtin.os.tag == .linux) std.os.linux.getpid() else std.c.getpid();
    const largest = host_memory.largestInTree(pid) orelse return error.Unreadable;
    try std.testing.expect(largest.resident_bytes >= held.len);
}
