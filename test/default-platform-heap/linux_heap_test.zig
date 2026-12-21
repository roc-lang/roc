//! Checks how the Linux default platform's runtime
//! (`src/default_platform/linux_runtime.zig`) gets memory from the kernel.
//!
//! Repro for https://github.com/roc-lang/roc/issues/14402
//!
//! build.zig links this test against the runtime object compiled from
//! `linux_runtime.zig` with the same settings as the object Roc ships. The
//! runtime exits the process when it cannot allocate, so every case runs in a
//! forked child and the test checks how that child ended. The runtime makes
//! Linux system calls, so the tests skip on other hosts.

const std = @import("std");
const builtin = @import("builtin");
const linux = std.os.linux;

extern fn roc_alloc(length: usize, alignment: usize) callconv(.c) *anyopaque;
extern fn roc_realloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque;
extern fn roc_dealloc(ptr: *anyopaque, alignment: usize) callconv(.c) void;

const alignment = 8;

/// Child exit statuses. The runtime itself exits with status 1 when it crashes.
const exit_ok = 0;
const exit_runtime_crashed = 1;
const exit_break_moved = 90;
const exit_wrong_contents = 91;
const exit_allocated = 92;
const exit_wrong_address = 93;

const ChildError = error{ PipeFailed, ForkFailed, WaitFailed };

/// How a child ended, and the start of what it wrote to stderr.
const ChildResult = struct {
    status: u32,
    stderr_buf: [256]u8,
    stderr_len: usize,

    fn stderr(self: *const ChildResult) []const u8 {
        return self.stderr_buf[0..self.stderr_len];
    }

    fn expectExit(self: *const ChildResult, expected: u32) error{TestUnexpectedResult}!void {
        if (linux.W.IFEXITED(self.status) and linux.W.EXITSTATUS(self.status) == expected) return;
        if (linux.W.IFEXITED(self.status)) {
            std.debug.print("child exited with status {d}, expected {d}; stderr:\n{s}\n", .{
                linux.W.EXITSTATUS(self.status), expected, self.stderr(),
            });
        } else {
            std.debug.print("child was killed by signal {d}, expected exit status {d}; stderr:\n{s}\n", .{
                @as(u32, @backingInt(linux.W.TERMSIG(self.status))), expected, self.stderr(),
            });
        }
        return error.TestUnexpectedResult;
    }
};

/// Run `body` in a forked child, capturing its stderr.
fn runInChild(comptime body: fn (usize) noreturn, arg: usize) ChildError!ChildResult {
    var fds: [2]i32 = undefined;
    if (linux.errno(linux.pipe2(&fds, .{ .CLOEXEC = true })) != .SUCCESS) return error.PipeFailed;
    defer _ = linux.close(fds[0]);

    const fork_result = linux.fork();
    if (linux.errno(fork_result) != .SUCCESS) {
        _ = linux.close(fds[1]);
        return error.ForkFailed;
    }
    if (fork_result == 0) {
        _ = linux.dup2(fds[1], 2);
        // A bad memory access ends the child with SIGSEGV itself rather than
        // running a handler inherited from the test runner.
        const default_action: linux.Sigaction = .{
            .handler = .{ .handler = linux.SIG.DFL },
            .mask = linux.sigemptyset(),
            .flags = 0,
        };
        _ = linux.sigaction(.SEGV, &default_action, null);
        body(arg);
    }
    _ = linux.close(fds[1]);

    var result: ChildResult = .{ .status = 0, .stderr_buf = undefined, .stderr_len = 0 };
    while (result.stderr_len < result.stderr_buf.len) {
        const rest = result.stderr_buf[result.stderr_len..];
        const amount = linux.read(fds[0], rest.ptr, rest.len);
        if (linux.errno(amount) == .INTR) continue;
        if (linux.errno(amount) != .SUCCESS or amount == 0) break;
        result.stderr_len += amount;
    }

    var status: i32 = 0;
    while (true) {
        const waited = linux.waitpid(@intCast(fork_result), &status, 0);
        if (linux.errno(waited) == .INTR) continue;
        if (linux.errno(waited) != .SUCCESS) return error.WaitFailed;
        break;
    }
    result.status = @bitCast(status);
    return result;
}

/// Occupy the page right after the program break, so the break cannot grow.
/// The mapping fails if something is already there, which has the same effect;
/// either way the child checks that the break really is stuck.
fn blockProgramBreak() void {
    const page_size = std.heap.page_size_max;
    const initial_break = linux.brk(0);
    _ = linux.mmap(
        @ptrFromInt(std.mem.alignForward(usize, initial_break, page_size)),
        page_size,
        .{},
        .{ .TYPE = .PRIVATE, .ANONYMOUS = true, .FIXED_NOREPLACE = true },
        -1,
        0,
    );
    if (linux.brk(initial_break + 2 * page_size) != initial_break) linux.exit_group(exit_break_moved);
}

fn patternByte(i: usize) u8 {
    return @truncate(i *% 31 +% 7);
}

fn allocateWithBlockedBreak(length: usize) noreturn {
    blockProgramBreak();

    const first: [*]u8 = @ptrCast(roc_alloc(length, alignment));
    for (first[0..length], 0..) |*byte, i| byte.* = patternByte(i);

    const grown: [*]u8 = @ptrCast(roc_realloc(@ptrCast(first), 4 * length, alignment));
    for (grown[0..length], 0..) |byte, i| {
        if (byte != patternByte(i)) linux.exit_group(exit_wrong_contents);
    }
    @memset(grown[0 .. 4 * length], 0xaa);
    roc_dealloc(@ptrCast(grown), alignment);

    linux.exit_group(exit_ok);
}

/// Freed slots of one size are handed out again, newest first, and growing
/// within a slot does not move the allocation.
fn reuseFreedSlots(length: usize) noreturn {
    const first = roc_alloc(length, alignment);
    const second = roc_alloc(length, alignment);
    if (first == second) linux.exit_group(exit_wrong_address);
    roc_dealloc(first, alignment);
    roc_dealloc(second, alignment);
    if (roc_alloc(length, alignment) != second) linux.exit_group(exit_wrong_address);
    if (roc_alloc(length, alignment) != first) linux.exit_group(exit_wrong_address);
    if (roc_realloc(first, length + 1, alignment) != first) linux.exit_group(exit_wrong_address);
    linux.exit_group(exit_ok);
}

fn allocateHuge(length: usize) noreturn {
    _ = roc_alloc(length, alignment);
    linux.exit_group(exit_allocated);
}

test "Linux default platform allocates when the program break cannot grow" {
    if (comptime builtin.os.tag != .linux) return error.SkipZigTest;
    // A small allocation, and one larger than any small-object size class.
    for ([_]usize{ 40, 256 * 1024 }) |length| {
        const result = try runInChild(allocateWithBlockedBreak, length);
        try result.expectExit(exit_ok);
    }
}

test "Linux default platform reuses freed slots" {
    if (comptime builtin.os.tag != .linux) return error.SkipZigTest;
    for ([_]usize{ 40, 20 * 1024, 200 * 1024 }) |length| {
        const result = try runInChild(reuseFreedSlots, length);
        try result.expectExit(exit_ok);
    }
}

test "Linux default platform reports out of memory for every length near half the address space" {
    if (comptime builtin.os.tag != .linux) return error.SkipZigTest;
    const half = @as(usize, 1) << (@bitSizeOf(usize) - 1);
    // A 32-bit process on a 64-bit kernel can map half its address space, so
    // there only lengths whose 8-byte header takes them past it must fail.
    var length: usize = if (comptime @bitSizeOf(usize) == 32) half - 7 else half - 64;
    while (length <= half) : (length += 1) {
        const result = try runInChild(allocateHuge, length);
        errdefer std.debug.print("roc_alloc length: {d}\n", .{length});
        try result.expectExit(exit_runtime_crashed);
        try std.testing.expect(std.mem.find(u8, result.stderr(), "out of memory") != null);
    }
}
