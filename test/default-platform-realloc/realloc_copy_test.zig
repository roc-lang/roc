//! Counts the instructions the default platform's C-runtime `roc_realloc`
//! (`src/default_platform/c_runtime.zig`, the runtime for macOS and Windows)
//! executes per byte it copies.
//!
//! Growing an allocation copies its existing bytes into the new block. That
//! copy must move more than one byte per instruction: copying a byte at a time
//! makes every growing string or list pay several instructions per byte. The
//! count is exact rather than timed: a forked child runs one `roc_realloc`
//! under `PTRACE_SINGLESTEP`, so every instruction it executes is one stop.
//!
//! build.zig links this test against the runtime object compiled from
//! `c_runtime.zig` with the same settings as the object Roc ships. The test
//! supplies the C library functions that object calls, so the count covers
//! only `roc_realloc` and code this test controls. Counting needs ptrace, so
//! the test runs only on a Linux host and skips elsewhere.

const std = @import("std");
const builtin = @import("builtin");
const linux = std.os.linux;

extern fn roc_alloc(length: usize, alignment: usize) callconv(.c) *anyopaque;
extern fn roc_realloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque;

// The C library functions the runtime object calls. `malloc` hands out
// 16-byte-aligned pieces of a static arena and `free` keeps nothing, so their
// instruction counts do not depend on the allocation size.
var arena: [4 * 1024 * 1024]u8 align(16) = undefined;
var arena_used: usize = 0;

comptime {
    if (builtin.os.tag == .linux) {
        @export(&malloc, .{ .name = "malloc" });
        @export(&free, .{ .name = "free" });
        @export(&exit, .{ .name = "exit" });
        @export(&write, .{ .name = "write" });
        @export(&poll, .{ .name = "poll" });
        @export(&errnoLocation, .{ .name = "__errno_location" });
    }
}

fn malloc(size: usize) callconv(.c) ?*anyopaque {
    const start = std.mem.alignForward(usize, arena_used, 16);
    if (start + size > arena.len) return null;
    arena_used = start + size;
    return @ptrCast(&arena[start]);
}

fn free(_: ?*anyopaque) callconv(.c) void {}

fn exit(code: i32) callconv(.c) noreturn {
    linux.exit_group(code);
}

fn write(fd: i32, buf: [*]const u8, len: usize) callconv(.c) isize {
    const result = linux.write(fd, buf, len);
    const write_errno = linux.errno(result);
    if (write_errno == .SUCCESS) return @intCast(result);
    errno = @backingInt(write_errno);
    return -1;
}

var errno: c_int = 0;

fn errnoLocation() callconv(.c) *c_int {
    return &errno;
}

fn poll(fds: [*]linux.pollfd, count: linux.nfds_t, timeout: c_int) callconv(.c) c_int {
    return if (linux.errno(linux.poll(fds, count, timeout)) == .SUCCESS) 1 else -1;
}

/// Instructions one `roc_realloc` executes when it grows an allocation holding
/// `old_len` bytes to `2 * old_len` bytes.
const TraceError = error{
    ForkFailed,
    ChildDidNotStop,
    SingleStepFailed,
    ContinueFailed,
    TestUnexpectedResult,
    TestExpectedEqual,
};

fn reallocInstructions(old_len: usize) TraceError!u64 {
    const alignment = 8;
    const old: [*]u8 = @ptrCast(roc_alloc(old_len, alignment));
    for (old[0..old_len], 0..) |*byte, i| byte.* = @truncate(i *% 31 +% 7);

    const fork_result = linux.fork();
    if (linux.errno(fork_result) != .SUCCESS) return error.ForkFailed;
    const pid: linux.pid_t = @intCast(fork_result);

    if (pid == 0) {
        if (linux.errno(linux.ptrace(linux.PTRACE.TRACEME, 0, 0, 0, 0)) != .SUCCESS) linux.exit_group(90);
        _ = linux.kill(linux.getpid(), .STOP);
        const grown: [*]u8 = @ptrCast(roc_realloc(@ptrCast(old), 2 * old_len, alignment));
        // The second stop ends the count, so checking the copy is not counted.
        _ = linux.kill(linux.getpid(), .STOP);
        for (grown[0..old_len], 0..) |byte, i| {
            if (byte != @as(u8, @truncate(i *% 31 +% 7))) linux.exit_group(91);
        }
        linux.exit_group(0);
    }

    var status: i32 = 0;
    _ = linux.waitpid(pid, &status, 0);
    if (!linux.W.IFSTOPPED(@bitCast(status))) return error.ChildDidNotStop;

    var steps: u64 = 0;
    while (true) {
        if (linux.errno(linux.ptrace(linux.PTRACE.SINGLESTEP, pid, 0, 0, 0)) != .SUCCESS) return error.SingleStepFailed;
        _ = linux.waitpid(pid, &status, 0);
        if (!linux.W.IFSTOPPED(@bitCast(status))) return error.ChildDidNotStop;
        if (linux.W.STOPSIG(@bitCast(status)) == .STOP) break;
        steps += 1;
    }

    if (linux.errno(linux.ptrace(linux.PTRACE.CONT, pid, 0, 0, 0)) != .SUCCESS) return error.ContinueFailed;
    _ = linux.waitpid(pid, &status, 0);
    try std.testing.expect(linux.W.IFEXITED(@bitCast(status)));
    try std.testing.expectEqual(@as(u32, 0), linux.W.EXITSTATUS(@bitCast(status)));
    return steps;
}

test "default platform roc_realloc copies more than one byte per instruction" {
    if (comptime builtin.os.tag != .linux) return error.SkipZigTest;
    const small = 16 * 1024;
    const large = 2 * small;
    const small_steps = try reallocInstructions(small);
    const large_steps = try reallocInstructions(large);

    // The fixed work cancels out of the difference, which leaves the cost of
    // copying `large - small` more bytes.
    const extra_bytes: u64 = large - small;
    const extra_steps = large_steps - small_steps;
    if (extra_steps >= extra_bytes) {
        std.debug.print(
            "roc_realloc executed {d} instructions to copy {d} more bytes ({d} at {d} bytes, {d} at {d} bytes)\n",
            .{ extra_steps, extra_bytes, small_steps, small, large_steps, large },
        );
    }
    try std.testing.expect(extra_steps < extra_bytes);
}
