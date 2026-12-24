//! The heap-backed stack a cycle of derived procedures keeps its waiting
//! activations in, so that following a deeply nested value uses constant
//! native stack (design.md "Heap Frames").
//!
//! A frame stack lives in the native frame of the procedure that enters the
//! cycle. Its first records go in storage reserved beside its header, so a
//! shallow value allocates nothing. Deeper ones go in heap chunks that at
//! least double in size and never move, so a record's address is stable for
//! as long as the record is on the stack.
//!
//! Records hold plain bytes. Whoever pushes a record owns what its bytes mean:
//! nothing here retains, releases, or inspects a Roc value.

const std = @import("std");
const RocOps = @import("host_abi.zig").RocOps;

/// Every record starts at this alignment, the largest any Roc value has.
pub const record_alignment: u32 = 16;

/// The bytes at the end of every record that hold the point its procedure
/// resumes at, so a returning procedure finds them without knowing which
/// procedure is waiting.
pub const resume_bytes: u32 = 8;

/// The native storage for records beside the header.
pub const inline_bytes: u32 = 1024;

/// The least bytes of records a heap chunk holds.
const min_chunk_bytes: usize = 8 * 1024;

const header_words: u32 = 5;

/// The bytes a record with `slot_bytes` bytes of slots takes.
pub fn recordSize(slot_bytes: u32) u32 {
    return std.mem.alignForward(u32, slot_bytes + resume_bytes, record_alignment);
}

/// Where a record with `slot_bytes` bytes of slots holds its resume point.
pub fn resumeOffset(slot_bytes: u32) u32 {
    return recordSize(slot_bytes) - resume_bytes;
}

/// The native storage a frame stack takes on a target with `word_bytes`-byte
/// pointers, at `record_alignment`: its header, then its inline records.
pub fn storageSize(word_bytes: u32) u32 {
    return headerSize(word_bytes) + inline_bytes;
}

fn headerSize(word_bytes: u32) u32 {
    return std.mem.alignForward(u32, header_words * word_bytes, record_alignment);
}

/// A stack of records, in the native frame of the procedure that entered it.
pub const FrameStack = extern struct {
    /// The end of the last record: the start of the next one. First, so
    /// generated code reads it at the stack's own address.
    top: [*]align(record_alignment) u8,
    /// The end of the storage records are being pushed into.
    limit: [*]u8,
    /// The start of the current heap chunk's records, or of the inline ones.
    base: [*]align(record_alignment) u8,
    /// The heap chunk holding the last record; null while it is inline.
    chunk: ?*Chunk,
    /// An empty chunk kept for the next push that needs one, so a walk that
    /// crosses a chunk boundary repeatedly does not allocate each time.
    spare: ?*Chunk,

    comptime {
        std.debug.assert(@sizeOf(FrameStack) == header_words * @sizeOf(usize));
    }

    /// Start an empty stack in `storage`, which has `storageSize` bytes.
    pub fn enter(storage: [*]align(record_alignment) u8) void {
        const self: *FrameStack = @ptrCast(@alignCast(storage));
        const records: [*]align(record_alignment) u8 = @alignCast(storage + headerSize(@sizeOf(usize)));
        self.* = .{
            .top = records,
            .limit = records + inline_bytes,
            .base = records,
            .chunk = null,
            .spare = null,
        };
    }

    /// Release the stack's heap storage. Every record in a chunk has been
    /// popped.
    pub fn leave(self: *FrameStack, roc_ops: *RocOps) void {
        std.debug.assert(self.chunk == null);
        if (self.spare) |spare| freeChunk(spare, roc_ops);
    }

    /// Push a record of `size` bytes, a multiple of `record_alignment`, and
    /// return its start. Its bytes are undefined.
    pub inline fn push(self: *FrameStack, size: usize, roc_ops: *RocOps) [*]align(record_alignment) u8 {
        if (@intFromPtr(self.limit) - @intFromPtr(self.top) < size) self.enterChunk(size, roc_ops);
        const record = self.top;
        self.top = @alignCast(record + size);
        return record;
    }

    /// Pop the last record, which starts at `record`.
    pub inline fn pop(self: *FrameStack, record: [*]align(record_alignment) u8, roc_ops: *RocOps) void {
        self.top = record;
        // An entry's own record is first and stays until `leave`, so only a
        // heap chunk's records can all be popped.
        if (self.top == self.base) self.leaveChunk(roc_ops);
    }

    noinline fn enterChunk(self: *FrameStack, size: usize, roc_ops: *RocOps) void {
        @branchHint(.cold);
        const chunk = chunk: {
            if (self.spare) |spare| {
                self.spare = null;
                if (spare.bytes >= size) break :chunk spare;
                freeChunk(spare, roc_ops);
            }
            const current = @intFromPtr(self.limit) - @intFromPtr(self.base);
            const bytes = std.mem.alignForward(usize, @max(min_chunk_bytes, current *| 2, size), record_alignment);
            const chunk: *Chunk = @ptrCast(@alignCast(roc_ops.allocRaw(chunk_header_bytes + bytes, record_alignment)));
            chunk.bytes = bytes;
            break :chunk chunk;
        };
        chunk.below = self.chunk;
        chunk.below_top = self.top;
        chunk.below_limit = self.limit;
        chunk.below_base = self.base;
        self.chunk = chunk;
        self.top = chunk.records();
        self.base = chunk.records();
        self.limit = chunk.records() + chunk.bytes;
    }

    noinline fn leaveChunk(self: *FrameStack, roc_ops: *RocOps) void {
        @branchHint(.cold);
        const chunk = self.chunk orelse
            unreachable; // the entry's own record is inline and never popped
        self.chunk = chunk.below;
        self.top = chunk.below_top;
        self.limit = chunk.below_limit;
        self.base = chunk.below_base;
        // A spare was above this chunk, so it is at least twice the size and
        // the one worth keeping.
        if (self.spare == null) self.spare = chunk else freeChunk(chunk, roc_ops);
    }

    fn freeChunk(chunk: *Chunk, roc_ops: *RocOps) void {
        roc_ops.dealloc(@ptrCast(chunk), record_alignment);
    }
};

const chunk_header_bytes = std.mem.alignForward(usize, @sizeOf(Chunk), record_alignment);

const Chunk = extern struct {
    /// The bytes of records the chunk holds.
    bytes: usize,
    /// The storage the stack was pushing into when it entered this chunk.
    below: ?*Chunk,
    below_top: [*]align(record_alignment) u8,
    below_limit: [*]u8,
    below_base: [*]align(record_alignment) u8,

    fn records(self: *Chunk) [*]align(record_alignment) u8 {
        return @alignCast(@as([*]u8, @ptrCast(self)) + chunk_header_bytes);
    }
};

const TestStack = struct {
    storage: [storageSize(@sizeOf(usize))]u8 align(record_alignment) = undefined,

    fn enter(self: *TestStack) *FrameStack {
        FrameStack.enter(&self.storage);
        return @ptrCast(&self.storage);
    }
};

test "a shallow frame stack allocates nothing" {
    var env = @import("utils.zig").TestEnv.init(std.testing.allocator);
    defer env.deinit();
    var stack: TestStack = .{};
    const frames = stack.enter();
    const size = recordSize(40);
    try std.testing.expectEqual(@as(u32, 48), size);
    const entry = frames.push(size, env.getOps());
    const inner = frames.push(size, env.getOps());
    try std.testing.expectEqual(@intFromPtr(entry) + size, @intFromPtr(inner));
    frames.pop(inner, env.getOps());
    try std.testing.expectEqual(@intFromPtr(inner), @intFromPtr(frames.top));
    frames.leave(env.getOps());
    try std.testing.expectEqual(@as(usize, 0), env.total_allocations);
}

test "a deep frame stack keeps every record in place and frees every chunk" {
    var env = @import("utils.zig").TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();
    var stack: TestStack = .{};
    const frames = stack.enter();
    _ = frames.push(recordSize(0), ops);

    // Record sizes that differ, and one larger than a chunk would be.
    const sizeAt = struct {
        fn sizeAt(level: usize) u32 {
            return if (level == 500) recordSize(100_000) else recordSize(@intCast(8 + 24 * (level % 7)));
        }
    }.sizeAt;
    const depth = 50_000;
    const addresses = try std.testing.allocator.alloc(*align(record_alignment) usize, depth);
    defer std.testing.allocator.free(addresses);
    for (addresses, 0..) |*address, level| {
        const record = frames.push(sizeAt(level), ops);
        try std.testing.expect(std.mem.isAligned(@intFromPtr(record), record_alignment));
        address.* = @ptrCast(record);
        address.*.* = level;
    }
    var level: usize = depth;
    while (level != 0) {
        level -= 1;
        try std.testing.expectEqual(@intFromPtr(addresses[level]) + sizeAt(level), @intFromPtr(frames.top));
        try std.testing.expectEqual(level, addresses[level].*);
        frames.pop(@ptrCast(addresses[level]), ops);
    }
    frames.leave(ops);
    try std.testing.expect(env.total_allocations < 20);
}

test "an empty region at the end of a full chunk pops to where it was pushed" {
    var env = @import("utils.zig").TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();
    var stack: TestStack = .{};
    const frames = stack.enter();
    const bottom = frames.push(inline_bytes, ops);
    const region = frames.push(0, ops);
    try std.testing.expectEqual(@intFromPtr(bottom) + inline_bytes, @intFromPtr(region));
    // The record above the region starts a heap chunk.
    const record = frames.push(recordSize(8), ops);
    try std.testing.expect(frames.chunk != null);
    frames.pop(record, ops);
    frames.pop(region, ops);
    try std.testing.expectEqual(@intFromPtr(region), @intFromPtr(frames.top));
    try std.testing.expectEqual(@as(?*Chunk, null), frames.chunk);
    frames.leave(ops);
}

test "a frame stack crossing a chunk boundary repeatedly allocates once" {
    var env = @import("utils.zig").TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();
    var stack: TestStack = .{};
    const frames = stack.enter();
    const size = recordSize(inline_bytes - 2 * record_alignment);
    _ = frames.push(size, ops);
    for (0..1000) |_| {
        frames.pop(frames.push(size, ops), ops);
    }
    frames.leave(ops);
    try std.testing.expectEqual(@as(usize, 1), env.total_allocations);
}
