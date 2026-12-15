//! RocOps host used by compiler-owned inspected evaluation.
//!
//! This env records exactly what a real host can observe through `host_abi`:
//! callback kind, raw UTF-8 payload bytes, event order, and crash termination.
//! It also tracks allocations made through RocOps so tests can detect leaks or
//! clean up any surviving runtime allocations at the end of a run.

const std = @import("std");
const dev_diagnostics = @import("base").dev_diagnostics;
const Allocator = std.mem.Allocator;
const builtins = @import("builtins");
const crash_boundary_mod = @import("crash_boundary.zig");

const RocOps = builtins.host_abi.RocOps;
const JmpBuf = crash_boundary_mod.JmpBuf;
const longjmp = crash_boundary_mod.longjmp;

const RuntimeHostEnv = @This();

/// Diagnostic only: a bounded stack prefix, with exact call/byte totals for
/// that prefix. This does not change allocation policy or generated code.
const AllocationProfile = struct {
    const Counts = struct { calls: usize = 0, bytes: usize = 0 };
    entry_frame: usize = 0,
    sites: std.AutoHashMapUnmanaged([16]usize, Counts) = .empty,
};

/// Set the live root frame bounding allocation stack walks when profiling is enabled.
pub fn beginAllocationProfile(self: *RuntimeHostEnv, frame: usize) void {
    if (dev_diagnostics.isSet(.profile_allocations)) self.allocation_profile.entry_frame = frame;
}

fn profileAllocation(self: *RuntimeHostEnv, bytes: usize, frame: usize) void {
    if (comptime !dev_diagnostics.available) return;
    if (comptime @import("builtin").cpu.arch != .x86_64 or @import("builtin").os.tag != .linux) return;
    if (self.allocation_profile.entry_frame == 0) return;
    var stack: [16]usize = @splat(0);
    var fp = frame;
    var depth: usize = 0;
    // The root caller supplies the live stack bound. Native generated code
    // and builtins preserve frame pointers, as for compile-time failures.
    while (depth < stack.len and fp % @alignOf(usize) == 0 and fp >= frame and fp + 2 * @sizeOf(usize) <= self.allocation_profile.entry_frame) : (depth += 1) {
        const record: *const [2]usize = @ptrFromInt(fp);
        stack[depth] = record[1];
        if (record[0] <= fp) break;
        fp = record[0];
    }
    const entry = self.allocation_profile.sites.getOrPut(self.allocator, stack) catch oom("allocation profiling");
    if (!entry.found_existing) entry.value_ptr.* = .{};
    entry.value_ptr.calls += 1;
    entry.value_ptr.bytes += bytes;
}

/// Print accumulated allocation counts and bytes by stack, labeled with `root`,
/// when allocation profiling is enabled. Retains the recorded counts.
pub fn dumpAllocationProfile(self: *RuntimeHostEnv, root: usize) void {
    if (comptime !dev_diagnostics.available) return;
    if (!dev_diagnostics.isSet(.profile_allocations)) return;
    var entries = self.allocation_profile.sites.iterator();
    while (entries.next()) |entry| {
        std.debug.print("alloc-stack root={d} calls={d} bytes={d} frames={any}\n", .{ root, entry.value_ptr.calls, entry.value_ptr.bytes, entry.key_ptr.* });
    }
}

/// Bookkeeping stored at the start of every block handed to Roc code: a free
/// or reallocation reads the block's size and alignment back from the block
/// itself, and the live blocks form a list that `deinit` can release.
///
/// In safety-checked builds the payload sits `alignment` bytes past
/// `header_region`, so its address is a multiple of the requested alignment
/// and never of twice it. Code that leans on more alignment than it asked for
/// then misbehaves in every eval test instead of only on a host whose
/// allocator happens to differ, and a free or reallocation at a different
/// alignment than the allocation fails loudly: production hosts locate a
/// block from the alignment they are given. Release builds place the payload
/// right after `header_region` and check nothing.
const Header = extern struct {
    prev: ?*Header,
    next: ?*Header,
    size: usize,
    alignment: usize,

    const header_region = 32;
    const block_alignment: std.mem.Alignment = .@"32";
    const max_payload_alignment = 16;

    comptime {
        std.debug.assert(@sizeOf(Header) <= header_region);
        std.debug.assert(header_region % block_alignment.toByteUnits() == 0);
        std.debug.assert(max_payload_alignment < block_alignment.toByteUnits());
    }

    /// Bytes between `header_region` and a payload at `alignment`.
    fn payloadSkew(alignment: usize) usize {
        return if (std.debug.runtime_safety) alignment else 0;
    }

    fn fromPayload(ptr: *anyopaque) *Header {
        // payload = block start + header_region + skew, and the skew is less
        // than block_alignment, so rounding down recovers the start.
        const start = (@intFromPtr(ptr) - header_region) & ~(block_alignment.toByteUnits() - 1);
        return @ptrFromInt(start);
    }

    fn payload(self: *Header) [*]u8 {
        const bytes: [*]u8 = @ptrCast(self);
        return bytes + header_region + payloadSkew(self.alignment);
    }

    fn block(self: *Header) []align(32) u8 {
        const bytes: [*]align(32) u8 = @ptrCast(@alignCast(self));
        return bytes[0 .. header_region + payloadSkew(self.alignment) + self.size];
    }

    /// In safety-checked builds, fail loudly when `alignment` is not the one
    /// the block was allocated at.
    fn expectAlignment(self: *Header, alignment: usize, comptime operation: []const u8) void {
        if (std.debug.runtime_safety and self.alignment != alignment) {
            std.debug.panic("RuntimeHostEnv: " ++ operation ++ " at alignment {d} of a block allocated at alignment {d} (ptr=0x{x})", .{ alignment, self.alignment, @intFromPtr(self.payload()) });
        }
    }
};

/// Payload addresses of the live blocks, kept only in safety-checked builds
/// so that a double or foreign free fails loudly there.
const LiveSet = if (std.debug.runtime_safety) std.AutoHashMapUnmanaged(usize, void) else void;

/// Poison value written to the refcount slot on free in debug builds. Mirrors
/// `src/builtins/utils.zig` so double-free / use-after-free bugs fail loudly.
const POISON_VALUE: isize = @bitCast(if (@sizeOf(usize) == 8)
    @as(usize, 0xDEADBEEFDEADBEEF)
else
    @as(usize, 0xDEADBEEF));

/// Public enum `Termination`.
pub const Termination = enum {
    returned,
    crashed,
};

/// An owned one-way effect emitted by a run: its name and payload bytes.
pub const EffectEvent = struct {
    name: []u8,
    payload: []u8,
};

/// Borrowed view of an `EffectEvent`, valid only while the run owns it.
pub const EffectEventView = struct {
    name: []const u8,
    payload: []const u8,
};

/// Public union `HostEvent`.
pub const HostEvent = union(enum) {
    dbg: []u8,
    expect_failed: []u8,
    crashed: []u8,
    effect: EffectEvent,

    /// Return the ordinary message or an effect's payload. Callers comparing
    /// effect events must compare `EffectEvent.name` separately.
    pub fn bytes(self: HostEvent) []const u8 {
        return switch (self) {
            inline .dbg, .expect_failed, .crashed => |msg| msg,
            .effect => |effect| effect.payload,
        };
    }

    pub fn deinit(self: *HostEvent, allocator: std.mem.Allocator) void {
        switch (self.*) {
            inline .dbg, .expect_failed, .crashed => |msg| allocator.free(msg),
            .effect => |effect| {
                allocator.free(effect.name);
                allocator.free(effect.payload);
            },
        }
    }
};

/// Borrowed host event payload delivered to a live observer during test execution.
pub const HostEventView = union(enum) {
    dbg: []const u8,
    expect_failed: []const u8,
    crashed: []const u8,
    effect: EffectEventView,
};

/// Callback used to publish root-local host events as soon as they are recorded.
pub const EventCallback = struct {
    context: *anyopaque,
    notify: *const fn (*anyopaque, HostEventView) void,
};

/// Public struct `RecordedRun`.
pub const RecordedRun = struct {
    events: []HostEvent,
    termination: Termination,
    allocation_count: u32,

    pub fn dupe(self: RecordedRun, allocator: std.mem.Allocator) Allocator.Error!RecordedRun {
        var out = try allocator.alloc(HostEvent, self.events.len);
        var initialized: usize = 0;
        errdefer {
            for (out[0..initialized]) |*event| event.deinit(allocator);
            allocator.free(out);
        }

        for (self.events, 0..) |event, i| {
            out[i] = switch (event) {
                .dbg => |msg| .{ .dbg = try allocator.dupe(u8, msg) },
                .expect_failed => |msg| .{ .expect_failed = try allocator.dupe(u8, msg) },
                .crashed => |msg| .{ .crashed = try allocator.dupe(u8, msg) },
                .effect => |effect| effect: {
                    const name = try allocator.dupe(u8, effect.name);
                    errdefer allocator.free(name);
                    break :effect .{ .effect = .{
                        .name = name,
                        .payload = try allocator.dupe(u8, effect.payload),
                    } };
                },
            };
            initialized += 1;
        }

        return .{
            .events = out,
            .termination = self.termination,
            .allocation_count = self.allocation_count,
        };
    }

    pub fn deinit(self: *RecordedRun, allocator: std.mem.Allocator) void {
        for (self.events) |*event| event.deinit(allocator);
        allocator.free(self.events);
    }
};

/// Public union `CrashState`.
pub const CrashState = union(enum) {
    did_not_crash,
    crashed: []const u8,
};

/// Public value `LeakError`.
pub const LeakError = error{MemoryLeak};

allocator: std.mem.Allocator,
roc_ops: ?RocOps = null,
jmp_buf: JmpBuf = undefined,
active_jmp_buf: ?*JmpBuf = null,
termination: Termination = .returned,
events: std.ArrayListUnmanaged(HostEvent) = .empty,
/// The most recently allocated live block; blocks link through their headers.
live_blocks: ?*Header = null,
live_count: usize = 0,
live_set: LiveSet = if (std.debug.runtime_safety) .empty else {},
allocation_call_count: u32 = 0,
requested_bytes: if (dev_diagnostics.available) usize else void = if (dev_diagnostics.available) 0 else {},
allocation_profile: if (dev_diagnostics.available) AllocationProfile else void = if (dev_diagnostics.available) .{} else {},
event_callback: ?EventCallback = null,
expect_passed: []u64 = &.{},
expect_failed: []u64 = &.{},

pub fn init(allocator: std.mem.Allocator) RuntimeHostEnv {
    return .{ .allocator = allocator };
}

pub fn deinit(self: *RuntimeHostEnv) void {
    if (dev_diagnostics.available) self.allocation_profile.sites.deinit(self.allocator);
    self.resetObservation();
    self.freeRemainingAllocations();
    // Runtime byte leak checking is handled by the live block list itself, so
    // the safety set's backing allocations stay out of the caller's leak
    // reports.
    if (std.debug.runtime_safety) self.live_set.deinit(runtime_bytes_allocator);
}

/// Public function `resetObservation`.
pub fn resetObservation(self: *RuntimeHostEnv) void {
    for (self.events.items) |*event| event.deinit(self.allocator);
    self.events.clearAndFree(self.allocator);
    self.termination = .returned;
    self.active_jmp_buf = null;
}

/// Public function `resetAllocationTracker`.
pub fn resetAllocationTracker(self: *RuntimeHostEnv) void {
    self.freeRemainingAllocations();
    self.allocation_call_count = 0;
    if (dev_diagnostics.available) self.requested_bytes = 0;
}

/// Public function `checkForLeaks`.
pub fn checkForLeaks(self: *RuntimeHostEnv) LeakError!void {
    if (self.live_count > 0) return error.MemoryLeak;
}

/// Public function `allocationCallCount`.
pub fn allocationCallCount(self: *const RuntimeHostEnv) u32 {
    return self.allocation_call_count;
}

/// Install or clear the live host-event observer for this runtime environment.
pub fn setEventCallback(self: *RuntimeHostEnv, callback: ?EventCallback) void {
    self.event_callback = callback;
}

/// Bind the worker-local dense arrays used by generated test code.
pub fn setExpectCounters(self: *RuntimeHostEnv, passed: []u64, failed: []u64) void {
    std.debug.assert(passed.len == failed.len);
    self.expect_passed = passed;
    self.expect_failed = failed;
}

/// Native dev-code callback for one executed source `expect`.
pub fn rocExpectObserved(ops: *RocOps, site: u32, passed: u8) callconv(.c) void {
    const self: *RuntimeHostEnv = @ptrCast(@alignCast(ops.env));
    if (site >= self.expect_passed.len) {
        std.debug.panic("runtime expect observation site {d} exceeded {d} counters", .{ site, self.expect_passed.len });
    }
    const counts = if (passed != 0) self.expect_passed else self.expect_failed;
    counts[site] +|= 1;
}

/// Public function `get_ops`.
pub fn get_ops(self: *RuntimeHostEnv) *RocOps {
    if (self.roc_ops == null) {
        self.roc_ops = .{
            .env = @ptrCast(self),
            .roc_alloc = rocAllocFn,
            .roc_dealloc = rocDeallocFn,
            .roc_realloc = rocReallocFn,
            .roc_dbg = rocDbgFn,
            .roc_expect_failed = rocExpectFailedFn,
            .roc_crashed = rocCrashedFn,
            .hosted_fns = builtins.host_abi.emptyHostedFunctions(),
        };
    }
    return &self.roc_ops.?;
}

/// Public function `terminationState`.
pub fn terminationState(self: *const RuntimeHostEnv) Termination {
    return self.termination;
}

/// Public function `crashState`.
pub fn crashState(self: *const RuntimeHostEnv) CrashState {
    for (0..self.events.items.len) |i| {
        const idx = self.events.items.len - 1 - i;
        switch (self.events.items[idx]) {
            .crashed => |msg| return .{ .crashed = msg },
            .dbg, .expect_failed, .effect => {},
        }
    }
    return .did_not_crash;
}

/// Transfer ownership of the most recently recorded crash message to the
/// caller. The message must be freed with this environment's allocator.
pub fn takeCrashMessage(self: *RuntimeHostEnv) ?[]u8 {
    for (0..self.events.items.len) |i| {
        const idx = self.events.items.len - 1 - i;
        switch (self.events.items[idx]) {
            .crashed => |msg| {
                _ = self.events.orderedRemove(idx);
                return msg;
            },
            .dbg, .expect_failed, .effect => {},
        }
    }
    return null;
}

/// Public function `snapshot`.
pub fn snapshot(self: *const RuntimeHostEnv, allocator: std.mem.Allocator) Allocator.Error!RecordedRun {
    return RecordedRun.dupe(.{
        .events = self.events.items,
        .termination = self.termination,
        .allocation_count = @intCast(self.live_count),
    }, allocator);
}

/// Public struct `CrashBoundary`.
pub const CrashBoundary = crash_boundary_mod.CrashBoundary(RuntimeHostEnv, true);

/// Record a caught stack overflow exactly the way a Roc `crash` is recorded,
/// so callers report it as this run's ordinary crash outcome.
pub fn noteStackOverflow(self: *RuntimeHostEnv) void {
    self.noteCrash(crash_boundary_mod.STACK_OVERFLOW_MESSAGE);
}

/// Record a Roc crash that reached the host some other way than
/// `roc_crashed`, such as the interpreter's `error.Crash`, exactly the way
/// `roc_crashed` records one.
pub fn noteCrash(self: *RuntimeHostEnv, message: []const u8) void {
    self.appendEvent(.crashed, message);
    self.termination = .crashed;
}

/// Public function `enterCrashBoundary`.
pub fn enterCrashBoundary(self: *RuntimeHostEnv) CrashBoundary {
    return CrashBoundary.init(self);
}

fn appendEvent(
    self: *RuntimeHostEnv,
    comptime tag: std.meta.Tag(HostEvent),
    bytes: []const u8,
) void {
    const owned = self.allocator.dupe(u8, bytes) catch {
        std.debug.panic("RuntimeHostEnv: failed to allocate host event payload", .{});
    };
    self.events.append(self.allocator, @unionInit(HostEvent, @tagName(tag), owned)) catch {
        self.allocator.free(owned);
        std.debug.panic("RuntimeHostEnv: failed to append host event", .{});
    };
    if (self.event_callback) |callback| {
        callback.notify(callback.context, @unionInit(HostEventView, @tagName(tag), bytes));
    }
}

/// Record a caller-defined one-way effect in the same ordered stream as the
/// built-in runtime observations. Both strings are copied before this returns.
pub fn recordEffect(
    self: *RuntimeHostEnv,
    name: []const u8,
    payload: []const u8,
) Allocator.Error!void {
    const owned_name = try self.allocator.dupe(u8, name);
    errdefer self.allocator.free(owned_name);
    const owned_payload = try self.allocator.dupe(u8, payload);
    errdefer self.allocator.free(owned_payload);
    try self.events.append(self.allocator, .{ .effect = .{
        .name = owned_name,
        .payload = owned_payload,
    } });
    if (self.event_callback) |callback| {
        callback.notify(callback.context, .{ .effect = .{
            .name = name,
            .payload = payload,
        } });
    }
}

fn rocDbgFn(ops: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    const self: *RuntimeHostEnv = @ptrCast(@alignCast(ops.env));
    self.appendEvent(.dbg, bytes[0..len]);
}

fn rocExpectFailedFn(ops: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    const self: *RuntimeHostEnv = @ptrCast(@alignCast(ops.env));
    self.appendEvent(.expect_failed, bytes[0..len]);
}

fn rocCrashedFn(ops: *RocOps, bytes: [*]const u8, len: usize) callconv(.c) void {
    const self: *RuntimeHostEnv = @ptrCast(@alignCast(ops.env));
    self.crash(bytes[0..len]);
}

/// Record a crash of the running Roc program and leave through its crash boundary.
fn crash(self: *RuntimeHostEnv, message: []const u8) noreturn {
    self.noteCrash(message);
    const active_jmp_buf = self.active_jmp_buf orelse
        std.debug.panic("RuntimeHostEnv: roc_crashed called outside a crash boundary: {s}", .{message});
    self.active_jmp_buf = null;
    longjmp(active_jmp_buf, 1);
}

/// Message for a Roc allocation this host cannot satisfy.
const out_of_memory_message = "out of memory";

fn rocAllocFn(ops: *RocOps, length: usize, alignment: usize) callconv(.c) *anyopaque {
    const self: *RuntimeHostEnv = @ptrCast(@alignCast(ops.env));
    self.allocation_call_count += 1;
    if (dev_diagnostics.available) self.requested_bytes += length;
    if (dev_diagnostics.isSet(.profile_allocations)) self.profileAllocation(length, @frameAddress());
    const header = self.allocateBlock(length, alignment) orelse self.crash(out_of_memory_message);
    return @ptrCast(header.payload());
}

fn rocDeallocFn(ops: *RocOps, ptr: *anyopaque, alignment: usize) callconv(.c) void {
    const self: *RuntimeHostEnv = @ptrCast(@alignCast(ops.env));
    const header = self.liveHeader(ptr, "double-free or untracked free");
    header.expectAlignment(alignment, "dealloc");
    if (header.size >= @sizeOf(isize)) {
        const refcount_ptr: *align(1) isize = @ptrCast(ptr);
        refcount_ptr.* = POISON_VALUE;
    }
    self.freeBlock(header);
}

fn rocReallocFn(ops: *RocOps, ptr: *anyopaque, new_length: usize, alignment: usize) callconv(.c) *anyopaque {
    const self: *RuntimeHostEnv = @ptrCast(@alignCast(ops.env));
    self.allocation_call_count += 1;
    if (dev_diagnostics.available) self.requested_bytes += new_length;
    if (dev_diagnostics.isSet(.profile_allocations)) self.profileAllocation(new_length, @frameAddress());
    const old_header = self.liveHeader(ptr, "realloc of untracked memory");
    old_header.expectAlignment(alignment, "realloc");
    // Allocate the new block before releasing the old one, so a failure
    // leaves the old allocation intact and live.
    const new_header = self.allocateBlock(new_length, alignment) orelse self.crash(out_of_memory_message);
    const copy_size = @min(old_header.size, new_length);
    @memcpy(new_header.payload()[0..copy_size], old_header.payload()[0..copy_size]);
    self.freeBlock(old_header);
    return @ptrCast(new_header.payload());
}

// Use a non-tracing allocator for Roc runtime bytes. RuntimeHostEnv's live
// block list powers these tests' leak checks, so the underlying allocator
// does not need to track the same bytes a second time.
const runtime_bytes_allocator = @import("base").runtimeBytesAllocator();

/// Allocate a live block for a payload of `size` bytes at `alignment`, or
/// null if the block cannot be allocated.
fn allocateBlock(self: *RuntimeHostEnv, size: usize, alignment: usize) ?*Header {
    switch (alignment) {
        1, 2, 4, 8, 16 => {},
        else => std.debug.panic("RuntimeHostEnv: unsupported alignment {d}", .{alignment}),
    }
    // `size` is Roc-controlled and can be anywhere up to `maxInt(usize)`.
    const block_len = std.math.add(usize, Header.header_region + Header.payloadSkew(alignment), size) catch return null;
    const block = runtime_bytes_allocator.alignedAlloc(u8, Header.block_alignment, block_len) catch return null;
    const header: *Header = @ptrCast(@alignCast(block.ptr));
    header.* = .{ .prev = null, .next = self.live_blocks, .size = size, .alignment = alignment };
    if (std.debug.runtime_safety) {
        self.live_set.put(runtime_bytes_allocator, @intFromPtr(header.payload()), {}) catch {
            std.debug.panic("RuntimeHostEnv: failed to track allocation", .{});
        };
    }
    if (self.live_blocks) |next| next.prev = header;
    self.live_blocks = header;
    self.live_count += 1;
    return header;
}

/// The header of the live block whose payload is `ptr`.
fn liveHeader(self: *RuntimeHostEnv, ptr: *anyopaque, comptime misuse: []const u8) *Header {
    if (std.debug.runtime_safety and !self.live_set.contains(@intFromPtr(ptr))) {
        std.debug.panic("RuntimeHostEnv: " ++ misuse ++ " at ptr=0x{x}", .{@intFromPtr(ptr)});
    }
    return Header.fromPayload(ptr);
}

/// Unlink and free one live block.
fn freeBlock(self: *RuntimeHostEnv, header: *Header) void {
    if (std.debug.runtime_safety) _ = self.live_set.remove(@intFromPtr(header.payload()));
    if (header.prev) |prev| prev.next = header.next else self.live_blocks = header.next;
    if (header.next) |next| next.prev = header.prev;
    self.live_count -= 1;
    runtime_bytes_allocator.free(header.block());
}

fn freeRemainingAllocations(self: *RuntimeHostEnv) void {
    while (self.live_blocks) |header| self.freeBlock(header);
}

fn oom(comptime context: []const u8) noreturn {
    std.debug.panic("RuntimeHostEnv: out of memory during {s}", .{context});
}

test "RuntimeHostEnv records raw dbg and expect payloads exactly" {
    var env = RuntimeHostEnv.init(std.testing.allocator);
    defer env.deinit();

    const ops = env.get_ops();

    const dbg_msg = "\"hello\"";
    const expect_msg = "expect failed";
    ops.roc_dbg(ops, dbg_msg.ptr, dbg_msg.len);
    ops.roc_expect_failed(ops, expect_msg.ptr, expect_msg.len);

    try std.testing.expectEqual(@as(usize, 2), env.events.items.len);
    try std.testing.expectEqualStrings(dbg_msg, env.events.items[0].bytes());
    try std.testing.expectEqualStrings(expect_msg, env.events.items[1].bytes());
    try std.testing.expectEqual(Termination.returned, env.terminationState());
}

test "RuntimeHostEnv records crash payload and termination, then leaves through the crash boundary" {
    var env = RuntimeHostEnv.init(std.testing.allocator);
    defer env.deinit();

    const ops = env.get_ops();
    const crash_msg = "boom";
    var crash_boundary = env.enterCrashBoundary();
    defer crash_boundary.deinit();
    if (crash_boundary.set() == 0) ops.crash(crash_msg);

    try std.testing.expectEqual(@as(usize, 1), env.events.items.len);
    try std.testing.expectEqualStrings(crash_msg, env.events.items[0].bytes());
    try std.testing.expectEqual(Termination.crashed, env.terminationState());
    switch (env.crashState()) {
        .did_not_crash => return error.TestUnexpectedResult,
        .crashed => |msg| try std.testing.expectEqualStrings(crash_msg, msg),
    }
}

test "RuntimeHostEnv crashes out of memory when its header plus the requested length overflows usize" {
    var env = RuntimeHostEnv.init(std.testing.allocator);
    defer env.deinit();

    const ops = env.get_ops();
    var crash_boundary = env.enterCrashBoundary();
    defer crash_boundary.deinit();
    if (crash_boundary.set() == 0) {
        _ = ops.roc_alloc(ops, std.math.maxInt(usize) - 17, 8);
        return error.TestUnexpectedResult;
    }

    try std.testing.expectEqual(@as(usize, 0), env.live_count);
    switch (env.crashState()) {
        .did_not_crash => return error.TestUnexpectedResult,
        .crashed => |msg| try std.testing.expectEqualStrings(out_of_memory_message, msg),
    }
}

test "RuntimeHostEnv keeps the old block live when a realloc's header plus length overflows usize" {
    var env = RuntimeHostEnv.init(std.testing.allocator);
    defer env.deinit();

    const ops = env.get_ops();
    const live = ops.roc_alloc(ops, 16, 8);
    var crash_boundary = env.enterCrashBoundary();
    defer crash_boundary.deinit();
    if (crash_boundary.set() == 0) {
        _ = ops.roc_realloc(ops, live, std.math.maxInt(usize) - 17, 8);
        return error.TestUnexpectedResult;
    }

    try std.testing.expectEqual(@as(usize, 1), env.live_count);
    switch (env.crashState()) {
        .did_not_crash => return error.TestUnexpectedResult,
        .crashed => |msg| try std.testing.expectEqualStrings(out_of_memory_message, msg),
    }
    ops.roc_dealloc(ops, live, 8);
}

const CrashingCallback = struct {
    ops: *RocOps,
    /// The callback returns normally when this is false, so it is not
    /// `noreturn` and the guarded body is free to tail-call it.
    should_crash: bool,
    /// Set just before crashing, so the test can tell the callback ran.
    entered: bool = false,
    returned: bool = false,
    inputs: [6]u64 = .{ 1, 2, 3, 4, 5, 6 },
    sum: u64 = 0,

    /// Keeps several values live across calls, so its frame saves many
    /// callee-saved registers and fills a large scratch buffer. Both overwrite
    /// the stack the guarded body returns through if the body's frame is gone
    /// by the time `roc_crashed` longjmps back to it.
    noinline fn run(self: *CrashingCallback) void {
        const a = self.inputs[0];
        const b = self.inputs[1];
        const c = self.inputs[2];
        const d = self.inputs[3];
        const e = self.inputs[4];
        const f = self.inputs[5];
        fillScratch();
        self.entered = true;
        if (self.should_crash) self.ops.crash("boom from a guarded callback");
        fillScratch();
        self.sum = a *% b +% c *% d +% e *% f;
        self.returned = true;
    }

    noinline fn fillScratch() void {
        var scratch: [4096]u8 = undefined;
        const volatile_scratch: *volatile [4096]u8 = &scratch;
        for (volatile_scratch) |*byte| byte.* = 0xAA;
    }
};

test "CrashBoundary.run recovers from a crash raised through roc_ops by the guarded callback" {
    // The boundary's guarded body calls `setjmp` and then the callback. If the
    // callback were tail-called, the frame `setjmp` saved would be gone by the
    // time `roc_crashed` longjmps back, and optimized builds would crash here.
    var env = RuntimeHostEnv.init(std.testing.allocator);
    defer env.deinit();

    var outer_buf: JmpBuf = undefined;

    // Crashing and returning runs alternate through the same boundary type.
    const crash_plan = [_]bool{ true, false, true, true, false };
    for (crash_plan) |should_crash| {
        env.resetObservation();
        env.active_jmp_buf = &outer_buf;

        var callback: CrashingCallback = .{ .ops = env.get_ops(), .should_crash = should_crash };
        var crash_boundary = env.enterCrashBoundary();
        // A failed check below must still unregister the boundary's
        // thread-wide stack overflow recovery before later tests run.
        errdefer crash_boundary.deinit();
        const jumped = try crash_boundary.run(CrashingCallback, &callback, CrashingCallback.run);

        try std.testing.expect(callback.entered);
        try std.testing.expectEqual(env.get_ops(), callback.ops);
        try std.testing.expectEqual(&env, crash_boundary.env);
        try std.testing.expectEqual(@as(?*JmpBuf, &outer_buf), crash_boundary.prev_jmp_buf);
        if (should_crash) {
            try std.testing.expect(jumped != 0);
            try std.testing.expect(!callback.returned);
            try std.testing.expectEqual(Termination.crashed, env.terminationState());
            switch (env.crashState()) {
                .did_not_crash => return error.TestUnexpectedResult,
                .crashed => |msg| try std.testing.expectEqualStrings("boom from a guarded callback", msg),
            }
        } else {
            try std.testing.expectEqual(@as(c_int, 0), jumped);
            try std.testing.expect(callback.returned);
            try std.testing.expectEqual(@as(u64, 44), callback.sum);
            try std.testing.expectEqual(Termination.returned, env.terminationState());
            try std.testing.expectEqual(CrashState.did_not_crash, env.crashState());
        }

        crash_boundary.deinit();
        try std.testing.expectEqual(@as(?*JmpBuf, &outer_buf), env.active_jmp_buf);
        try std.testing.expect(!crash_boundary.recovery_registered);
    }
}

test "RuntimeHostEnv records and snapshots structured effects in order" {
    var env = RuntimeHostEnv.init(std.testing.allocator);
    defer env.deinit();

    const ops = env.get_ops();
    const dbg_msg = "before";
    ops.roc_dbg(ops, dbg_msg.ptr, dbg_msg.len);
    try env.recordEffect("toast", "hello");

    var recorded = try env.snapshot(std.testing.allocator);
    defer recorded.deinit(std.testing.allocator);
    try std.testing.expectEqual(@as(usize, 2), recorded.events.len);
    switch (recorded.events[1]) {
        .effect => |effect| {
            try std.testing.expectEqualStrings("toast", effect.name);
            try std.testing.expectEqualStrings("hello", effect.payload);
        },
        .dbg, .expect_failed, .crashed => return error.TestUnexpectedResult,
    }
}
