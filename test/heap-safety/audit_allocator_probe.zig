//! Checks this host's default platform runtime, macOS or Linux, built with the
//! auditing allocator (`src/default_platform/audit_allocator.zig`). build.zig
//! links this program against a runtime object compiled from `c_runtime.zig` or
//! `linux_runtime.zig` by the function that builds the objects `roc` embeds,
//! with the allocator switched on, so what is checked is the code behind the
//! `roc_alloc`, `roc_realloc` and `roc_dealloc` a compiled Roc program calls.
//!
//! It does not check that a `roc` built with `-Daudit-allocator` embeds objects
//! with the allocator on, and it links the object without the process
//! entrypoint a standalone program has. `ci/run_heap_safety_differential.sh
//! --require-audited` checks the first for a `roc` it is given, and
//! `.github/workflows/main_heap_safety.yml` runs it on one after each merge.
//!
//! Each check that must fault runs in a forked child whose own handler compares
//! the fault address with the one the check expects, so a fault anywhere else
//! fails. The allocation under test has others before and after it, so what
//! faults is its own inaccessible page and not unused address space. A plain
//! executable rather than a Zig test, because those children would inherit the
//! test runner's protocol pipe.
//!
//! Exits 0 silently when every check passes. Otherwise prints `FAIL:` lines and
//! exits 1.

const std = @import("std");
const builtin = @import("builtin");

const is_linux = builtin.os.tag == .linux;

extern fn roc_alloc(length: usize, alignment: usize) callconv(.c) *anyopaque;
extern fn roc_realloc(ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque;
extern fn roc_dealloc(ptr: *anyopaque, alignment: usize) callconv(.c) void;
extern fn roc_default_runtime_init() callconv(.c) void;

extern fn fork() c_int;
extern fn waitpid(pid: c_int, status: *c_int, options: c_int) c_int;
extern fn _exit(code: c_int) noreturn;
extern fn close(fd: c_int) c_int;
extern fn pipe(fds: *[2]c_int) c_int;
extern fn open(path: [*:0]const u8, flags: c_int, ...) c_int;
extern fn dup2(old_fd: c_int, new_fd: c_int) c_int;
extern fn read(fd: c_int, buf: [*]u8, len: usize) isize;
extern fn sigaction(sig: std.c.SIG, action: ?*const std.c.Sigaction, old_action: ?*std.c.Sigaction) c_int;

const canary_byte: u8 = 0xA5;

/// A multiple of the page size the allocator works in, whatever the kernel's.
const whole_pages: usize = @max(16384, std.heap.page_size_max);

/// What a child's own fault handler exits with.
const exit_no_fault = 40;
const exit_fault_at_expected_address = 41;
const exit_fault_elsewhere = 42;
/// What the allocator exits with when it finds its canary overwritten.
const exit_canary = 134;

var failures: usize = 0;

fn fail(comptime format: []const u8, args: anytype) void {
    std.debug.print("FAIL: " ++ format ++ "\n", args);
    failures += 1;
}

fn bytesOf(ptr: *anyopaque) [*]volatile u8 {
    return @ptrCast(ptr);
}

const Outcome = union(enum) {
    exited: u8,
    signaled: u32,
};

/// What the last child wrote to stderr, up to the length of the buffer.
var child_stderr_buffer: [4096]u8 = undefined;
var child_stderr: []const u8 = "";

fn runInChild(comptime body: fn () void) Outcome {
    var stderr_pipe: [2]c_int = undefined;
    if (pipe(&stderr_pipe) != 0) @panic("pipe failed");
    const pid = fork();
    if (pid == 0) {
        _ = dup2(stderr_pipe[1], 2);
        _ = close(stderr_pipe[0]);
        _ = close(stderr_pipe[1]);
        body();
        _exit(exit_no_fault);
    }
    _ = close(stderr_pipe[1]);
    var len: usize = 0;
    while (len < child_stderr_buffer.len) {
        const count = read(stderr_pipe[0], child_stderr_buffer[len..].ptr, child_stderr_buffer.len - len);
        if (count <= 0) break;
        len += @intCast(count);
    }
    _ = close(stderr_pipe[0]);
    child_stderr = child_stderr_buffer[0..len];
    var status: c_int = 0;
    _ = waitpid(pid, &status, 0);
    const bits: u32 = @bitCast(status);
    const signal = bits & 0x7f;
    return if (signal == 0) .{ .exited = @intCast((bits >> 8) & 0xff) } else .{ .signaled = signal };
}

var expected_fault_address: usize = 0;
var expected_fault_len: usize = 0;

fn onFault(_: std.c.SIG, info: *const std.c.siginfo_t, _: ?*anyopaque) callconv(.c) void {
    const address = @intFromPtr(if (is_linux) info.fields.sigfault.addr else info.addr);
    const expected = address -% expected_fault_address < expected_fault_len;
    _exit(if (expected) exit_fault_at_expected_address else exit_fault_elsewhere);
}

/// Makes the next fault in this process exit with whether it was at `address`.
fn expectFaultAt(address: usize) void {
    expectFaultIn(address, 1);
}

/// Makes the next fault in this process exit with whether it was in the `len`
/// bytes at `address`.
fn expectFaultIn(address: usize, len: usize) void {
    expected_fault_address = address;
    expected_fault_len = len;
    const action: std.c.Sigaction = .{
        .handler = .{ .sigaction = onFault },
        .mask = std.mem.zeroes(std.c.sigset_t),
        .flags = std.c.SA.SIGINFO,
    };
    _ = sigaction(.SEGV, &action, null);
    _ = sigaction(.BUS, &action, null);
}

/// The number of entries in the kernel's map of this process, which Linux
/// lists one to a line.
fn mapEntryCount() usize {
    const fd = open("/proc/self/maps", 0);
    if (fd < 0) @panic("could not open /proc/self/maps");
    defer _ = close(fd);
    var count: usize = 0;
    var buffer: [4096]u8 = undefined;
    while (true) {
        const len = read(fd, &buffer, buffer.len);
        if (len < 0) @panic("could not read /proc/self/maps");
        if (len == 0) return count;
        count += std.mem.count(u8, buffer[0..@intCast(len)], "\n");
    }
}

/// An allocation with others before and after it.
fn allocBetweenOthers(length: usize, alignment: usize) [*]volatile u8 {
    _ = roc_alloc(1, 8);
    const bytes = bytesOf(roc_alloc(length, alignment));
    _ = roc_alloc(length, alignment);
    return bytes;
}

fn readOnePastEnd(comptime length: usize, comptime alignment: usize) fn () void {
    return struct {
        fn body() void {
            const bytes = allocBetweenOthers(length, alignment);
            expectFaultAt(@intFromPtr(bytes) + length);
            _ = bytes[length];
        }
    }.body;
}

fn writeOnePastEnd() void {
    const bytes = allocBetweenOthers(48, 16);
    expectFaultAt(@intFromPtr(bytes) + 48);
    bytes[48] = 0;
}

fn readOnePastEndAfterRealloc() void {
    const bytes = bytesOf(roc_realloc(roc_alloc(24, 8), 4096, 8));
    _ = roc_alloc(4096, 8);
    expectFaultAt(@intFromPtr(bytes) + 4096);
    _ = bytes[4096];
}

fn readAfterFree() void {
    const bytes = allocBetweenOthers(64, 8);
    roc_dealloc(@volatileCast(bytes), 8);
    expectFaultAt(@intFromPtr(bytes));
    _ = bytes[0];
}

fn readOldPointerAfterRealloc() void {
    const bytes = allocBetweenOthers(64, 8);
    _ = roc_realloc(@volatileCast(bytes), 128, 8);
    expectFaultAt(@intFromPtr(bytes));
    _ = bytes[0];
}

/// The second free faults reading the bookkeeping just before the allocation.
fn freeTwice() void {
    const bytes = allocBetweenOthers(64, 8);
    roc_dealloc(@volatileCast(bytes), 8);
    expectFaultIn(@intFromPtr(bytes) - 64, 64);
    roc_dealloc(@volatileCast(bytes), 8);
}

/// A length of 100 at alignment 16 leaves 12 bytes before the page boundary.
fn writeFirstCanaryByteThenFree() void {
    const ptr = roc_alloc(100, 16);
    bytesOf(ptr)[100] = 0;
    roc_dealloc(ptr, 16);
}

fn writeLastCanaryByteThenRealloc() void {
    const ptr = roc_alloc(100, 16);
    bytesOf(ptr)[111] = 0;
    _ = roc_realloc(ptr, 200, 16);
}

/// With the runtime's own handlers installed, as in a running Roc program, a
/// heap fault must not be reported as a stack overflow. The macOS runtime lets
/// it end the process by its signal, and the Linux one reports its address. The fault is taken on a thread whose stack is itself an audited
/// allocation, which puts the stack pointer close to the faulting address, as
/// it is when a program's allocations reach the addresses below its stack.
fn readOnePastEndUnderRuntimeHandlers() void {
    roc_default_runtime_init();

    const stack_size = 16 * 16384;
    const stack = roc_alloc(stack_size, 16384);
    var attr: std.c.pthread_attr_t = undefined;
    var thread: std.c.pthread_t = undefined;
    if (std.c.pthread_attr_init(&attr) != .SUCCESS) _exit(exit_no_fault);
    if (std.c.pthread_attr_setstack(&attr, stack, stack_size) != .SUCCESS) _exit(exit_no_fault);
    if (std.c.pthread_create(&thread, &attr, readOnePastEndOnThread, null) != .SUCCESS) _exit(exit_no_fault);
    _ = std.c.pthread_join(thread, null);
}

fn readOnePastEndOnThread(_: ?*anyopaque) callconv(.c) ?*anyopaque {
    const bytes = bytesOf(roc_alloc(64, 8));
    _ = bytes[64];
    return null;
}

/// A stack overflow must still be reported as one: status 1, from the
/// runtime's handler.
fn overflowStackUnderRuntimeHandlers() void {
    roc_default_runtime_init();
    _ = recurse(0);
}

fn recurse(depth: usize) usize {
    var frame: [512]u8 = undefined;
    const bytes: [*]volatile u8 = &frame;
    bytes[0] = @truncate(depth);
    return @call(.never_tail, recurse, .{depth + 1}) + bytes[0];
}

fn expectFault(comptime name: []const u8, comptime body: fn () void) void {
    switch (runInChild(body)) {
        .exited => |code| if (code == exit_no_fault) {
            fail("{s}: no fault", .{name});
        } else if (code == exit_fault_elsewhere) {
            fail("{s}: faulted at another address", .{name});
        } else if (code != exit_fault_at_expected_address) {
            fail("{s}: exited {d}", .{ name, code });
        },
        .signaled => |signal| fail("{s}: killed by signal {d}", .{ name, signal }),
    }
}

fn stderrHas(text: []const u8) bool {
    return std.mem.find(u8, child_stderr, text) != null;
}

const stack_overflow_message = "Roc application overflowed its stack memory\n";

fn expectCanaryExit(comptime name: []const u8, comptime body: fn () void) void {
    switch (runInChild(body)) {
        .exited => |code| {
            if (code != exit_canary) fail("{s}: exited {d}, expected {d}", .{ name, code, exit_canary });
            if (!stderrHas("audit allocator: write past the end of an allocation\n")) fail("{s}: wrote \"{s}\"", .{ name, child_stderr });
        },
        .signaled => |signal| fail("{s}: killed by signal {d}", .{ name, signal }),
    }
}

/// Every byte of an allocation is usable and holds one junk value, a grown
/// allocation keeps its bytes and gets junk after them, and a shrunk one keeps
/// its prefix.
fn checkAllocation(length: usize, alignment: usize) void {
    const ptr = roc_alloc(length, alignment);
    const bytes = bytesOf(ptr);
    if (@intFromPtr(ptr) % alignment != 0) fail("alloc({d}, {d}) is misaligned", .{ length, alignment });

    for (0..length) |i| {
        if (bytes[i] != bytes[0] or bytes[i] == 0 or bytes[i] == canary_byte) {
            fail("alloc({d}, {d}) byte {d} is not junk", .{ length, alignment, i });
            break;
        }
    }
    const junk: u8 = if (length == 0) 0 else bytes[0];
    for (0..length) |i| bytes[i] = @truncate(i *% 31 +% 7);

    const grown_length = length * 2 + 3;
    const grown_ptr = roc_realloc(ptr, grown_length, alignment);
    const grown = bytesOf(grown_ptr);
    if (@intFromPtr(grown_ptr) % alignment != 0) fail("realloc to ({d}, {d}) is misaligned", .{ grown_length, alignment });
    for (0..grown_length) |i| {
        const expected: u8 = if (i < length) @truncate(i *% 31 +% 7) else junk;
        if (length != 0 and grown[i] != expected) {
            fail("realloc from {d} to ({d}, {d}) has the wrong byte {d}", .{ length, grown_length, alignment, i });
            break;
        }
    }

    const shrunk_length = length / 2;
    const shrunk_ptr = roc_realloc(grown_ptr, shrunk_length, alignment);
    const shrunk = bytesOf(shrunk_ptr);
    for (0..shrunk_length) |i| {
        if (shrunk[i] != @as(u8, @truncate(i *% 31 +% 7))) {
            fail("realloc from {d} to ({d}, {d}) has the wrong byte {d}", .{ grown_length, shrunk_length, alignment, i });
            break;
        }
    }
    roc_dealloc(shrunk_ptr, alignment);
}

pub fn main() void {
    for ([_]usize{ 0, 1, 7, 8, 23, 24, 100, 4095, 4096, 4097, 16384, 16385, 100_000 }) |length| {
        for ([_]usize{ 1, 2, 8, 16, 64, 4096, 16384, 65536 }) |alignment| {
            checkAllocation(length, alignment);
        }
    }

    // An address is never handed out again.
    var highest: usize = 0;
    for (0..2000) |i| {
        const ptr = roc_alloc(24 + i % 5, 8);
        if (@intFromPtr(ptr) <= highest) {
            fail("allocation {d} reused an address", .{i});
            break;
        }
        highest = @intFromPtr(ptr);
        roc_dealloc(ptr, 8);
    }

    // Linux limits a process's map entries, so released allocations must not
    // keep theirs.
    if (is_linux) {
        const before = mapEntryCount();
        for (0..1000) |_| roc_dealloc(roc_alloc(24, 8), 8);
        const after = mapEntryCount();
        if (after > before + 2) fail("1000 released allocations left {d} map entries", .{after - before});
    }

    expectFault("read one past a zero-length allocation", readOnePastEnd(0, 8));
    expectFault("read one past 64 bytes at alignment 8", readOnePastEnd(64, 8));
    expectFault("read one past 64 bytes at alignment 1", readOnePastEnd(64, 1));
    expectFault("read one past three pages", readOnePastEnd(3 * whole_pages, 16));
    expectFault("read one past an allocation of its alignment", readOnePastEnd(4 * whole_pages, 4 * whole_pages));
    expectFault("read one past whole pages at a larger alignment", readOnePastEnd(whole_pages, 4 * whole_pages));
    expectFault("write one past 48 bytes at alignment 16", writeOnePastEnd);
    expectFault("read one past a reallocated allocation", readOnePastEndAfterRealloc);
    expectFault("read after free", readAfterFree);
    expectFault("read the old pointer after realloc", readOldPointerAfterRealloc);
    expectFault("free twice", freeTwice);

    expectCanaryExit("write the first byte past the end, then free", writeFirstCanaryByteThenFree);
    expectCanaryExit("write the last byte before the page, then realloc", writeLastCanaryByteThenRealloc);

    switch (runInChild(readOnePastEndUnderRuntimeHandlers)) {
        .signaled => |signal| if (is_linux or (signal != @backingInt(std.c.SIG.SEGV) and signal != @backingInt(std.c.SIG.BUS))) {
            fail("heap fault under the runtime's handlers: killed by signal {d}", .{signal});
        },
        .exited => |code| if (!is_linux or code != 1 or !stderrHas("Roc process terminated by a segmentation fault at address ")) {
            fail("heap fault under the runtime's handlers: exited {d} and wrote \"{s}\"", .{ code, child_stderr });
        },
    }
    if (stderrHas(stack_overflow_message)) fail("heap fault under the runtime's handlers: reported as a stack overflow", .{});

    switch (runInChild(overflowStackUnderRuntimeHandlers)) {
        .exited => |code| if (code != 1 or !stderrHas(stack_overflow_message)) {
            fail("stack overflow under the runtime's handlers: exited {d} and wrote \"{s}\"", .{ code, child_stderr });
        },
        .signaled => |signal| fail("stack overflow under the runtime's handlers: killed by signal {d}", .{signal}),
    }

    if (failures != 0) std.process.exit(1);
}
