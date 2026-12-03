//! Fast, deterministic scoped bump-arena allocator for non-escaping LIR allocations.
//!
//! Backed strictly by `RocOps.alloc` / `RocOps.dealloc` so compiled Roc programs
//! stay freestanding (zero libc or `std.mem.Allocator` dependency).
//!
//! Contract (proven in `tools/verify_arena/verify_arena.py`, Rules A3/A5/A10):
//! - Allocations inside a scope bump `cursor` monotonically within the active slab
//!   (`aligned = (cursor + align - 1) & ~(align - 1); next = aligned + size`).
//! - When a request does not fit in the active slab, `allocSlow` allocates a chained
//!   slab (geometric growth capped at `max_slab_bytes`, or exact fit for oversized
//!   requests) and links `slab.prev = current_slab`.
//! - `mark()` captures `{ slab, cursor, limit }` in 3 words with zero allocation.
//! - `reset(saved_mark, roc_ops)` restores `cursor = saved_mark.cursor` in O(1) when
//!   still in the same slab, or walks and frees every overflow slab allocated after
//!   `saved_mark` with zero leaks.
//! - Arena-allocated objects carry no reference count and are never passed to
//!   `roc_dealloc` individually; lifetime safety is guaranteed statically by
//!   `src/lir/escape_arena.zig`.

const std = @import("std");
const host_abi = @import("host_abi.zig");
const utils = @import("utils.zig");

const RocOps = host_abi.RocOps;

/// Default initial slab size (16 KiB) for a fresh scoped arena.
pub const default_slab_bytes: usize = 16 * 1024;

/// Maximum geometric slab size (1 MiB) before slabs stay fixed at 1 MiB
/// (oversized single requests still allocate an exact-sized dedicated slab).
pub const max_slab_bytes: usize = 1024 * 1024;

/// Minimum alignment of every slab header and slab allocation.
pub const slab_alignment: usize = 16;

/// Header stored at byte offset 0 of every heap slab owned by a `ScopedArena`.
pub const SlabHeader = extern struct {
    prev: ?*SlabHeader,
    total_bytes: usize,
    alignment: usize,
    _pad: usize = 0,
};

comptime {
    std.debug.assert(@sizeOf(SlabHeader) % slab_alignment == 0);
}

/// Snapshot of a `ScopedArena`'s position at scope entry, restored at scope exit.
pub const Mark = extern struct {
    slab: ?*SlabHeader,
    cursor: usize,
    limit: usize,
};

/// Scoped bump allocator with O(1) mark/reset and chained overflow slabs.
pub const ScopedArena = extern struct {
    cursor: usize = 0,
    limit: usize = 0,
    current_slab: ?*SlabHeader = null,

    /// Initialize an empty arena (allocates no memory until the first allocation).
    pub fn init() ScopedArena {
        return .{};
    }

    /// Capture the current arena state so a matching `reset` can bulk-free every
    /// allocation made after this point.
    pub inline fn mark(self: *const ScopedArena) Mark {
        return .{
            .slab = self.current_slab,
            .cursor = self.cursor,
            .limit = self.limit,
        };
    }

    /// Allocate `size` bytes aligned to `alignment` (must be a non-zero power of two).
    /// Zero-sized requests return a non-null aligned sentinel without advancing `cursor`.
    pub inline fn alloc(self: *ScopedArena, size: usize, alignment: usize, roc_ops: *RocOps) [*]u8 {
        std.debug.assert(alignment > 0 and (alignment & (alignment - 1)) == 0);
        if (size == 0) {
            return @ptrFromInt(alignment);
        }
        const mask = alignment - 1;
        // Guard against overflow when cursor == 0 (empty arena) or near address top.
        if (self.cursor <= self.limit) {
            const aligned = (self.cursor +| mask) & ~mask;
            if (aligned >= self.cursor and size <= self.limit - aligned) {
                self.cursor = aligned + size;
                return @ptrFromInt(aligned);
            }
        }
        return self.allocSlow(size, alignment, roc_ops);
    }

    /// Allocate a fresh chained slab and satisfy `(size, alignment)` from it.
    noinline fn allocSlow(self: *ScopedArena, size: usize, alignment: usize, roc_ops: *RocOps) [*]u8 {
        // Always allocate the backing slab with `slab_alignment` (16B) so every
        // Roc host (`TestEnv`, Wasm, libc) is supported, and reserve up to
        // `alignment - 1` intra-slab padding bytes for over-aligned requests.
        const max_pad: usize = if (alignment > slab_alignment) alignment - 1 else 0;
        const min_slab = @sizeOf(SlabHeader) +| max_pad +| size;
        if (min_slab < size) {
            utils.builtinInvariant(roc_ops, "scoped arena allocation size overflowed address space");
        }

        const prev_size: usize = if (self.current_slab) |s| s.total_bytes else 0;
        const grown: usize = if (prev_size == 0)
            default_slab_bytes
        else
            @min(prev_size *| 2, max_slab_bytes);
        const slab_bytes = @max(grown, min_slab);

        const raw = roc_ops.alloc(slab_alignment, slab_bytes);
        const slab: *SlabHeader = @ptrCast(@alignCast(raw));
        slab.* = .{
            .prev = self.current_slab,
            .total_bytes = slab_bytes,
            .alignment = slab_alignment,
        };
        const base_addr = @intFromPtr(raw);
        const payload_start = base_addr + @sizeOf(SlabHeader);
        const mask = alignment - 1;
        const payload_addr = (payload_start + mask) & ~mask;
        std.debug.assert(payload_addr + size <= base_addr + slab_bytes);
        self.current_slab = slab;
        self.cursor = payload_addr + size;
        self.limit = base_addr + slab_bytes;
        return @ptrFromInt(payload_addr);
    }

    /// Restore the arena to `saved_mark`, freeing any overflow slabs created after it.
    pub inline fn reset(self: *ScopedArena, saved_mark: Mark, roc_ops: *RocOps) void {
        if (self.current_slab == saved_mark.slab) {
            std.debug.assert(saved_mark.cursor <= self.cursor);
            self.cursor = saved_mark.cursor;
            self.limit = saved_mark.limit;
            return;
        }
        self.resetSlow(saved_mark, roc_ops);
    }

    /// Free every chained slab back to `saved_mark.slab` and restore cursor/limit.
    noinline fn resetSlow(self: *ScopedArena, saved_mark: Mark, roc_ops: *RocOps) void {
        var slab = self.current_slab;
        while (slab) |cur| {
            if (cur == saved_mark.slab) break;
            const prev = cur.prev;
            const slab_align = cur.alignment;
            roc_ops.dealloc(@ptrCast(cur), slab_align);
            slab = prev;
        }
        std.debug.assert(slab == saved_mark.slab);
        self.current_slab = saved_mark.slab;
        self.cursor = saved_mark.cursor;
        self.limit = saved_mark.limit;
    }

    /// Release all slabs owned by this arena.
    pub fn deinit(self: *ScopedArena, roc_ops: *RocOps) void {
        self.reset(.{ .slab = null, .cursor = 0, .limit = 0 }, roc_ops);
    }
};

test "scoped arena fast-path reuse and alignment" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();

    var arena = ScopedArena.init();
    defer arena.deinit(ops);

    const outer = arena.mark();
    // Trigger initial slab allocation.
    const first = arena.alloc(32, 16, ops);
    try std.testing.expectEqual(@as(usize, 0), @intFromPtr(first) % 16);
    const allocs_after_first = env.total_allocations;
    try std.testing.expectEqual(@as(usize, 1), allocs_after_first);

    // Repeated inner scopes reuse the same slab with zero extra roc_alloc calls.
    const alignments = [_]usize{ 1, 2, 4, 8, 16, 32, 64 };
    for (0..10) |iter| {
        const inner = arena.mark();
        for (alignments) |a| {
            const p = arena.alloc(13 + iter, a, ops);
            try std.testing.expectEqual(@as(usize, 0), @intFromPtr(p) % a);
            @memset(p[0 .. 13 + iter], @truncate(iter + a));
        }
        // Zero-sized allocation returns non-null aligned pointer.
        const z = arena.alloc(0, 8, ops);
        try std.testing.expectEqual(@as(usize, 8), @intFromPtr(z));
        arena.reset(inner, ops);
    }
    try std.testing.expectEqual(allocs_after_first, env.total_allocations);

    arena.reset(outer, ops);
    try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}

test "scoped arena multi-slab overflow, nested marks, and oversized allocs leak nothing" {
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();

    var arena = ScopedArena.init();
    defer arena.deinit(ops);

    const m0 = arena.mark();
    const p0 = arena.alloc(1024, 8, ops);
    @memset(p0[0..1024], 0xAA);

    const m1 = arena.mark();
    // Force multiple chained slabs + an oversized allocation > default_slab_bytes.
    for (0..40) |_| {
        const p = arena.alloc(2048, 16, ops);
        try std.testing.expectEqual(@as(usize, 0), @intFromPtr(p) % 16);
        @memset(p[0..2048], 0x55);
    }
    const huge = arena.alloc(default_slab_bytes * 3 + 77, 64, ops);
    try std.testing.expectEqual(@as(usize, 0), @intFromPtr(huge) % 64);
    huge[0] = 0x42;
    huge[default_slab_bytes * 3 + 76] = 0x99;
    try std.testing.expect(env.allocation_map.count() >= 3);

    // Resetting to m1 frees all overflow slabs while keeping m0's data intact.
    arena.reset(m1, ops);
    try std.testing.expectEqual(@as(usize, 1), env.allocation_map.count());
    for (p0[0..1024]) |b| try std.testing.expectEqual(@as(u8, 0xAA), b);

    // Resetting to m0 frees the initial slab too.
    arena.reset(m0, ops);
    try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}
