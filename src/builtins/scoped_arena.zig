//! Fast, deterministic scoped bump-arena allocator for non-escaping LIR allocations.
//!
//! Backed strictly by `RocOps.alloc` / `RocOps.dealloc` so compiled Roc programs
//! stay freestanding (zero libc or `std.mem.Allocator` dependency).
//!
//! Contract (proven for 32-bit and 64-bit bitvectors in `tools/verify_arena/verify_arena.py`):
//! - Allocations inside a scope bump `cursor` monotonically within the active slab:
//!   `aligned = (cursor +| (align - 1)) & ~(align - 1)` with explicit bounds check
//!   `aligned >= cursor and aligned <= limit and size <= limit - aligned`.
//! - When a request does not fit in the active slab, `allocSlow` checks
//!   `@sizeOf(SlabHeader) + max_pad + size` for address-space overflow (crashing via
//!   `roc_ops.crash` on overflow), allocates a chained 16-byte-aligned backing slab,
//!   and links `slab.prev = current_slab`.
//! - `mark()` captures `{ cursor, limit, slab }` in 3 words with zero allocation.
//! - `reset(saved_mark, roc_ops)` restores `cursor = saved_mark.cursor` in O(1) when
//!   still in the same slab, or walks and releases every overflow slab allocated after
//!   `saved_mark`.
//! - A released slab is not always returned to the host: the arena keeps at most ONE
//!   spare slab (the largest released so far, never larger than `max_slab_bytes`) and
//!   `allocSlow` reuses it when it is big enough. Without this, a scope or loop
//!   iteration that crosses a slab boundary would call `roc_alloc` and `roc_dealloc`
//!   on every entry. `deinit` returns the spare slab too, so nothing leaks.
//! - `resetRetainingFirstSlab(saved_mark, roc_ops)` keeps the root slab warm across
//!   loop iterations even when the loop entered with an empty arena (`saved_mark.slab == null`),
//!   while still freeing any overflow slabs created during an iteration.
//! - Arena-allocated objects carry no reference count and are never passed to
//!   `roc_dealloc` individually; lifetime safety is guaranteed statically by
//!   `src/lir/arena_lower.zig`.

const std = @import("std");
const host_abi = @import("host_abi.zig");

const RocOps = host_abi.RocOps;

/// Default initial slab size (2 KiB) for a fresh scoped arena; subsequent slabs
/// double geometrically up to `max_slab_bytes` so short-lived loop scopes avoid
/// paying a large initial slab while heavy workloads amortize quickly.
pub const default_slab_bytes: usize = 2 * 1024;

/// Maximum geometric slab size (1 MiB) before slabs stay fixed at 1 MiB
/// (oversized single requests still allocate an exact-sized dedicated slab).
pub const max_slab_bytes: usize = 1024 * 1024;

/// Minimum alignment of every slab header and backing slab allocation.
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
/// Field order matches `ScopedArena` for single-copy snapshots/restores.
pub const Mark = extern struct {
    cursor: usize,
    limit: usize,
    slab: ?*SlabHeader,
};

/// Scoped bump allocator with O(1) mark/reset and chained overflow slabs.
pub const ScopedArena = extern struct {
    cursor: usize = 0,
    limit: usize = 0,
    current_slab: ?*SlabHeader = null,
    /// At most one released slab kept for reuse (see `releaseSlab`). Not part of `Mark`:
    /// a spare slab is never on the active chain, so no mark can refer to it.
    spare_slab: ?*SlabHeader = null,

    /// Initialize an empty arena (allocates no memory until the first allocation).
    pub fn init() ScopedArena {
        return .{};
    }

    /// Capture the current arena state so a matching `reset` can bulk-free every
    /// allocation made after this point.
    pub inline fn mark(self: *const ScopedArena) Mark {
        return .{
            .cursor = self.cursor,
            .limit = self.limit,
            .slab = self.current_slab,
        };
    }

    /// Checked minimum slab byte count needed to hold `SlabHeader`, worst-case
    /// intra-slab alignment padding, and `size` payload bytes.
    /// Returns `null` if the required byte count overflows `usize`.
    pub fn checkedMinSlab(size: usize, alignment: usize) ?usize {
        std.debug.assert(alignment > 0 and (alignment & (alignment - 1)) == 0);
        // Backing slabs are always aligned to `slab_alignment` (16B) and
        // `@sizeOf(SlabHeader)` is a multiple of `slab_alignment`, so
        // `payload_start % slab_alignment == 0`. Worst-case padding for a
        // power-of-two `alignment > slab_alignment` is therefore
        // `alignment - slab_alignment`.
        const max_pad: usize = if (alignment > slab_alignment) alignment - slab_alignment else 0;
        const header_and_pad = std.math.add(usize, @sizeOf(SlabHeader), max_pad) catch return null;
        return std.math.add(usize, header_and_pad, size) catch return null;
    }

    /// Allocate `size` bytes aligned to `alignment` (must be a non-zero power of two).
    /// Zero-sized requests return a non-null aligned sentinel without advancing `cursor`.
    pub inline fn alloc(self: *ScopedArena, size: usize, alignment: usize, roc_ops: *RocOps) [*]u8 {
        std.debug.assert(alignment > 0 and (alignment & (alignment - 1)) == 0);
        std.debug.assert(self.cursor <= self.limit);
        if (size == 0) {
            return @ptrFromInt(alignment);
        }
        const mask = alignment - 1;
        // Guard against wraparound and against `aligned` stepping past `self.limit`
        // (e.g., an over-aligned request near the end of the active slab).
        const aligned = (self.cursor +| mask) & ~mask;
        if (aligned >= self.cursor and aligned <= self.limit and size <= self.limit - aligned) {
            self.cursor = aligned + size;
            return @ptrFromInt(aligned);
        }
        return self.allocSlow(size, alignment, roc_ops);
    }

    /// Allocate a fresh chained slab and satisfy `(size, alignment)` from it.
    noinline fn allocSlow(self: *ScopedArena, size: usize, alignment: usize, roc_ops: *RocOps) [*]u8 {
        // Always allocate the backing slab with `slab_alignment` (16B) so every
        // Roc host (`TestEnv`, Wasm, libc) is supported, and reserve up to
        // `alignment - slab_alignment` intra-slab padding bytes for over-aligned requests.
        const min_slab = checkedMinSlab(size, alignment) orelse {
            roc_ops.crash("scoped arena allocation size overflowed address space");
        };

        // Reuse the spare slab when it can hold the request. It satisfies the same
        // preconditions the placement proof needs of a fresh slab: `slab_alignment`
        // aligned and `total_bytes >= min_slab`.
        var slab: *SlabHeader = undefined;
        var slab_bytes: usize = undefined;
        if (self.takeSpare(min_slab)) |spare| {
            slab = spare;
            slab_bytes = spare.total_bytes;
            spare.prev = self.current_slab;
        } else {
            const prev_size: usize = if (self.current_slab) |s| s.total_bytes else 0;
            const grown: usize = if (prev_size == 0)
                default_slab_bytes
            else
                @min(prev_size *| 2, max_slab_bytes);
            slab_bytes = @max(grown, min_slab);

            const raw = roc_ops.alloc(slab_alignment, slab_bytes);
            slab = @ptrCast(@alignCast(raw));
            slab.* = .{
                .prev = self.current_slab,
                .total_bytes = slab_bytes,
                .alignment = slab_alignment,
            };
        }
        const base_addr = @intFromPtr(slab);
        std.debug.assert(base_addr % slab_alignment == 0);
        const payload_start = base_addr + @sizeOf(SlabHeader);
        const payload_addr: usize = if (alignment <= slab_alignment)
            payload_start
        else blk: {
            // Because `payload_start % slab_alignment == 0`, adding
            // `alignment - slab_alignment` (rather than `alignment - 1`) gives
            // the exact aligned address while staying `<= base_addr + slab_bytes - size`.
            const max_pad = alignment - slab_alignment;
            const mask = alignment - 1;
            break :blk (payload_start + max_pad) & ~mask;
        };
        std.debug.assert(payload_addr >= payload_start);
        std.debug.assert(payload_addr % alignment == 0);
        std.debug.assert(payload_addr + size <= base_addr + slab_bytes);
        self.current_slab = slab;
        self.cursor = payload_addr + size;
        self.limit = base_addr + slab_bytes;
        return @ptrFromInt(payload_addr);
    }

    /// Take the spare slab if it is at least `min_bytes` large.
    fn takeSpare(self: *ScopedArena, min_bytes: usize) ?*SlabHeader {
        const spare = self.spare_slab orelse return null;
        if (spare.total_bytes < min_bytes) return null;
        self.spare_slab = null;
        return spare;
    }

    /// Give up a slab that has left the active chain. Keeps it as the spare slab when
    /// it is no larger than `max_slab_bytes` and larger than the current spare;
    /// otherwise returns it (or the smaller old spare) to the host. The arena therefore
    /// holds at most one spare slab of at most `max_slab_bytes`.
    fn releaseSlab(self: *ScopedArena, slab: *SlabHeader, roc_ops: *RocOps) void {
        if (slab.total_bytes <= max_slab_bytes) {
            if (self.spare_slab) |old| {
                if (old.total_bytes >= slab.total_bytes) {
                    roc_ops.dealloc(@ptrCast(slab), slab.alignment);
                    return;
                }
                roc_ops.dealloc(@ptrCast(old), old.alignment);
            }
            self.spare_slab = slab;
            return;
        }
        roc_ops.dealloc(@ptrCast(slab), slab.alignment);
    }

    /// Restore the arena to `saved_mark`, releasing any overflow slabs created after it.
    pub inline fn reset(self: *ScopedArena, saved_mark: Mark, roc_ops: *RocOps) void {
        if (self.current_slab == saved_mark.slab) {
            std.debug.assert(saved_mark.cursor <= self.cursor);
            std.debug.assert(saved_mark.limit == self.limit);
            self.cursor = saved_mark.cursor;
            self.limit = saved_mark.limit;
            return;
        }
        self.resetSlow(saved_mark, roc_ops);
    }

    /// Restore the arena at the end of a loop iteration while keeping a single
    /// root slab warm when `saved_mark` was captured on an empty arena.
    ///
    /// - If `saved_mark.slab != null`, behaves identically to `reset`.
    /// - If `saved_mark.slab == null` and at least one slab exists, frees any
    ///   chained overflow slabs down to the root slab and rewinds `cursor` to the
    ///   start of the root slab when `root.total_bytes <= max_slab_bytes` (so
    ///   subsequent iterations perform zero `roc_alloc`/`roc_dealloc` calls while
    ///   never pinning a pathological oversized slab across iterations). The
    ///   enclosing `reset` releases the retained root slab on scope exit.
    pub inline fn resetRetainingFirstSlab(self: *ScopedArena, saved_mark: Mark, roc_ops: *RocOps) void {
        if (saved_mark.slab != null) {
            self.reset(saved_mark, roc_ops);
            return;
        }
        const cur = self.current_slab orelse return;
        if (cur.prev == null and cur.total_bytes <= max_slab_bytes) {
            const base_addr = @intFromPtr(cur);
            self.cursor = base_addr + @sizeOf(SlabHeader);
            self.limit = base_addr + cur.total_bytes;
            return;
        }
        self.resetRetainingFirstSlabSlow(roc_ops);
    }

    /// Release every chained slab back to `saved_mark.slab` and restore cursor/limit.
    noinline fn resetSlow(self: *ScopedArena, saved_mark: Mark, roc_ops: *RocOps) void {
        var slab = self.current_slab;
        while (slab) |cur| {
            if (cur == saved_mark.slab) break;
            const prev = cur.prev;
            self.releaseSlab(cur, roc_ops);
            slab = prev;
        }
        std.debug.assert(slab == saved_mark.slab);
        self.current_slab = saved_mark.slab;
        self.cursor = saved_mark.cursor;
        self.limit = saved_mark.limit;
    }

    /// Release overflow slabs until only the root slab (`prev == null`) remains;
    /// retain the root slab if its size is at most `max_slab_bytes`, otherwise
    /// release it as well so one-off huge allocations are not pinned across loops.
    noinline fn resetRetainingFirstSlabSlow(self: *ScopedArena, roc_ops: *RocOps) void {
        var slab = self.current_slab orelse return;
        while (slab.prev) |prev| {
            self.releaseSlab(slab, roc_ops);
            slab = prev;
        }
        if (slab.total_bytes > max_slab_bytes) {
            self.releaseSlab(slab, roc_ops);
            self.current_slab = null;
            self.cursor = 0;
            self.limit = 0;
            return;
        }
        const base_addr = @intFromPtr(slab);
        self.current_slab = slab;
        self.cursor = base_addr + @sizeOf(SlabHeader);
        self.limit = base_addr + slab.total_bytes;
    }

    /// Release all slabs owned by this arena.
    pub fn deinit(self: *ScopedArena, roc_ops: *RocOps) void {
        self.reset(.{ .cursor = 0, .limit = 0, .slab = null }, roc_ops);
        if (self.spare_slab) |spare| {
            roc_ops.dealloc(@ptrCast(spare), spare.alignment);
            self.spare_slab = null;
        }
    }

    /// Number of slabs this arena currently holds from the host: the active chain
    /// plus the spare slab. For tests.
    fn heldSlabCount(self: *const ScopedArena) usize {
        var n: usize = @intFromBool(self.spare_slab != null);
        var slab = self.current_slab;
        while (slab) |cur| : (slab = cur.prev) n += 1;
        return n;
    }
};

test "scoped arena fast-path reuse and alignment" {
    const utils = @import("utils.zig");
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

    // Leaving the outermost scope keeps the one slab as the spare; `deinit` returns it.
    arena.reset(outer, ops);
    try std.testing.expectEqual(@as(usize, 1), env.allocation_map.count());
    arena.deinit(ops);
    try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}

test "scoped arena C1 regression: over-aligned alloc near slab limit and after odd oversized slab" {
    const utils = @import("utils.zig");
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();

    var arena = ScopedArena.init();
    defer arena.deinit(ops);

    // Case 1: fill the active slab close to `limit` (`limit` is always 16-byte aligned,
    // so leaving 15 bytes ensures any >=16B-aligned request rounds `aligned >= self.limit`),
    // then request an over-aligned allocation whose rounded `aligned` address exceeds `self.limit`.
    const slab1_payload = default_slab_bytes - @sizeOf(SlabHeader);
    _ = arena.alloc(slab1_payload - 15, 1, ops);
    try std.testing.expect(arena.limit - arena.cursor == 15);
    const p1 = arena.alloc(8, 64, ops);
    try std.testing.expectEqual(@as(usize, 0), @intFromPtr(p1) % 64);
    @memset(p1[0..8], 0xAB);
    // Must have switched to a fresh slab rather than underflowing `limit - aligned`.
    try std.testing.expectEqual(@as(usize, 2), env.allocation_map.count());
    try std.testing.expect(@intFromPtr(p1) + 8 <= arena.limit);

    // Case 2: allocate an odd-sized oversized slab (strictly larger than geometric
    // growth) so `cursor == limit` is NOT 16-byte aligned, then allocate a
    // 16-byte-aligned object (`aligned > limit`).
    const odd_huge_len = default_slab_bytes * 8 + 3;
    const huge = arena.alloc(odd_huge_len, 1, ops);
    huge[0] = 0x11;
    huge[odd_huge_len - 1] = 0x22;
    try std.testing.expectEqual(arena.cursor, arena.limit);

    const after_odd = arena.alloc(16, 16, ops);
    try std.testing.expectEqual(@as(usize, 0), @intFromPtr(after_odd) % 16);
    @memset(after_odd[0..16], 0xCD);
    try std.testing.expectEqual(@as(usize, 4), env.allocation_map.count());
    try std.testing.expect(@intFromPtr(after_odd) + 16 <= arena.limit);

    arena.deinit(ops);
    try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}

test "scoped arena C2 regression: checkedMinSlab rejects address-space overflow" {
    const max_u = std.math.maxInt(usize);
    try std.testing.expectEqual(@as(?usize, null), ScopedArena.checkedMinSlab(max_u, 16));
    try std.testing.expectEqual(@as(?usize, null), ScopedArena.checkedMinSlab(max_u - @sizeOf(SlabHeader) + 1, 16));
    try std.testing.expectEqual(@as(?usize, null), ScopedArena.checkedMinSlab(max_u - 64, 128));
    // Largest power of two in usize + header overflows.
    const top_align: usize = @as(usize, 1) << (@bitSizeOf(usize) - 1);
    try std.testing.expectEqual(@as(?usize, null), ScopedArena.checkedMinSlab(top_align, top_align));
    // Exact boundary that still fits succeeds.
    const exact_fit = max_u - @sizeOf(SlabHeader);
    try std.testing.expectEqual(@as(?usize, max_u), ScopedArena.checkedMinSlab(exact_fit, 16));

    // Check both pure checked arithmetic and the actual `allocSlow` crash path on POSIX.
    const builtin = @import("builtin");
    if (comptime builtin.os.tag == .linux or builtin.os.tag.isDarwin()) {
        const CrashHost = struct {
            fn rocAlloc(_: *RocOps, _: usize, _: usize) callconv(.c) *anyopaque {
                @trap();
            }
            fn rocDealloc(_: *RocOps, _: *anyopaque, _: usize) callconv(.c) void {}
            fn rocRealloc(_: *RocOps, _: *anyopaque, _: usize, _: usize) callconv(.c) *anyopaque {
                @trap();
            }
            fn rocMessage(_: *RocOps, _: [*]const u8, _: usize) callconv(.c) void {}
        };
        const pid = std.c.fork();
        if (pid < 0) return error.ForkFailed;
        if (pid == 0) {
            const default_action: std.c.Sigaction = .{
                .handler = .{ .handler = std.c.SIG.DFL },
                .mask = std.mem.zeroes(std.c.sigset_t),
                .flags = 0,
            };
            _ = std.c.sigaction(.ILL, &default_action, null);
            _ = std.c.sigaction(.TRAP, &default_action, null);
            var ops = RocOps{
                .env = undefined,
                .roc_alloc = &CrashHost.rocAlloc,
                .roc_dealloc = &CrashHost.rocDealloc,
                .roc_realloc = &CrashHost.rocRealloc,
                .roc_dbg = &CrashHost.rocMessage,
                .roc_expect_failed = &CrashHost.rocMessage,
                .roc_crashed = &CrashHost.rocMessage,
                .hosted_fns = host_abi.emptyHostedFunctions(),
            };
            var arena = ScopedArena.init();
            _ = arena.alloc(std.math.maxInt(usize) - 8, 16, &ops);
            std.c._exit(0);
        }
        var status: c_int = 0;
        while (std.c.waitpid(pid, &status, 0) < 0) {
            if (@as(std.c.E, @fromBackingInt(@intCast(std.c._errno().*))) != .INTR) return error.WaitFailed;
        }
        const raw: u32 = @bitCast(status);
        const signal = raw & 0x7f;
        try std.testing.expect(signal == @backingInt(std.c.SIG.ILL) or signal == @backingInt(std.c.SIG.TRAP));
    }
}

test "scoped arena M1 regression: resetRetainingFirstSlab keeps root slab warm across loop iterations" {
    const utils = @import("utils.zig");
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();

    var arena = ScopedArena.init();
    defer arena.deinit(ops);

    // Loop entered with an empty arena (`loop_mark.slab == null`).
    const loop_mark = arena.mark();
    try std.testing.expectEqual(@as(?*SlabHeader, null), loop_mark.slab);

    for (0..100) |iter| {
        const p = arena.alloc(256, 16, ops);
        try std.testing.expectEqual(@as(usize, 0), @intFromPtr(p) % 16);
        @memset(p[0..256], @truncate(iter));
        arena.resetRetainingFirstSlab(loop_mark, ops);
    }

    // Only 1 slab was ever allocated across all 100 iterations, and it stays warm.
    try std.testing.expectEqual(@as(usize, 1), env.total_allocations);
    try std.testing.expectEqual(@as(usize, 1), env.allocation_map.count());

    // An iteration that overflows into multiple slabs still collapses back to 1 warm slab.
    for (0..10) |_| {
        const big = arena.alloc(4096, 32, ops);
        @memset(big[0..4096], 0xEE);
    }
    try std.testing.expect(env.allocation_map.count() >= 2);
    arena.resetRetainingFirstSlab(loop_mark, ops);
    // The warm root slab plus one spare overflow slab.
    try std.testing.expectEqual(@as(usize, 2), env.allocation_map.count());
    try std.testing.expectEqual(@as(usize, 2), arena.heldSlabCount());

    // Subsequent ordinary iterations reuse the warm root slab with zero extra roc_alloc.
    const allocs_before = env.total_allocations;
    for (0..20) |_| {
        const q = arena.alloc(128, 8, ops);
        @memset(q[0..128], 0x33);
        arena.resetRetainingFirstSlab(loop_mark, ops);
    }
    try std.testing.expectEqual(allocs_before, env.total_allocations);

    // Enclosing scope exit releases the warm root slab; only the larger spare stays.
    arena.reset(loop_mark, ops);
    try std.testing.expectEqual(@as(usize, 1), env.allocation_map.count());
    try std.testing.expectEqual(@as(?*SlabHeader, null), arena.current_slab);

    // L2: A one-off oversized root slab (> max_slab_bytes) is NOT pinned across
    // iterations and never becomes the spare.
    const spare_before = arena.spare_slab;
    const huge = arena.alloc(max_slab_bytes + 4096, 16, ops);
    huge[0] = 0x77;
    try std.testing.expectEqual(@as(usize, 2), env.allocation_map.count());
    arena.resetRetainingFirstSlab(loop_mark, ops);
    try std.testing.expectEqual(@as(usize, 1), env.allocation_map.count());
    try std.testing.expectEqual(spare_before, arena.spare_slab);

    arena.deinit(ops);
    try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}

test "scoped arena multi-slab overflow, nested marks, and oversized allocs leak nothing" {
    const utils = @import("utils.zig");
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

    // Resetting to m1 releases all overflow slabs (keeping one as the spare) while
    // keeping m0's data intact.
    arena.reset(m1, ops);
    try std.testing.expectEqual(@as(usize, 2), env.allocation_map.count());
    for (p0[0..1024]) |b| try std.testing.expectEqual(@as(u8, 0xAA), b);

    // Resetting to m0 releases the initial slab too; the spare is the only slab left.
    arena.reset(m0, ops);
    try std.testing.expectEqual(@as(usize, 1), env.allocation_map.count());
    try std.testing.expect(arena.spare_slab.?.total_bytes <= max_slab_bytes);

    arena.deinit(ops);
    try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}

test "scoped arena spare slab: scopes that cross a slab boundary do not call the host every time" {
    const utils = @import("utils.zig");
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();

    // A loop entered with an empty arena whose iteration needs more than the root slab.
    {
        var arena = ScopedArena.init();
        defer arena.deinit(ops);
        const before = env.total_allocations;
        const m = arena.mark();
        for (0..100) |_| {
            _ = arena.alloc(10 * 1024, 8, ops);
            _ = arena.alloc(10 * 1024, 8, ops);
            arena.resetRetainingFirstSlab(m, ops);
        }
        try std.testing.expectEqual(@as(usize, 2), env.total_allocations - before);
    }

    // A loop entered with an almost full slab: every iteration overflows by a little.
    {
        var arena = ScopedArena.init();
        defer arena.deinit(ops);
        const before = env.total_allocations;
        _ = arena.alloc(default_slab_bytes - @sizeOf(SlabHeader) - 64, 8, ops);
        const m = arena.mark();
        for (0..100) |iter| {
            const p = arena.alloc(128, 8, ops);
            @memset(p[0..128], @truncate(iter));
            arena.resetRetainingFirstSlab(m, ops);
        }
        try std.testing.expectEqual(@as(usize, 2), env.total_allocations - before);
    }

    // A procedure scope entered repeatedly with an empty arena (a call in a hot loop).
    {
        var arena = ScopedArena.init();
        defer arena.deinit(ops);
        const before = env.total_allocations;
        for (0..100) |iter| {
            const m = arena.mark();
            const p = arena.alloc(64, 8, ops);
            @memset(p[0..64], @truncate(iter));
            arena.reset(m, ops);
        }
        try std.testing.expectEqual(@as(usize, 1), env.total_allocations - before);
    }

    try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}

test "scoped arena spare slab: at most one, never oversized, and too small a spare is not reused" {
    const utils = @import("utils.zig");
    var env = utils.TestEnv.init(std.testing.allocator);
    defer env.deinit();
    const ops = env.getOps();

    var arena = ScopedArena.init();
    defer arena.deinit(ops);

    const m0 = arena.mark();
    // Root (16 KiB), then a chain of growing overflow slabs, then an oversized one.
    for (0..64) |_| _ = arena.alloc(8 * 1024, 8, ops);
    _ = arena.alloc(max_slab_bytes + 1, 8, ops);
    try std.testing.expect(env.allocation_map.count() > 3);
    arena.reset(m0, ops);

    // Exactly one slab is kept, and it is not the oversized one.
    try std.testing.expectEqual(@as(usize, 1), env.allocation_map.count());
    const spare = arena.spare_slab.?;
    try std.testing.expect(spare.total_bytes <= max_slab_bytes);
    const spare_bytes = spare.total_bytes;

    // A request the spare cannot hold gets a fresh slab and leaves the spare alone.
    const allocs_before = env.total_allocations;
    const big = arena.alloc(spare_bytes, 8, ops);
    big[0] = 1;
    try std.testing.expectEqual(allocs_before + 1, env.total_allocations);
    try std.testing.expectEqual(@as(?*SlabHeader, spare), arena.spare_slab);

    // A request it can hold takes it, with no host call, and the data is usable.
    const small = arena.alloc(1024, 64, ops);
    try std.testing.expectEqual(@as(usize, 0), @intFromPtr(small) % 64);
    @memset(small[0..1024], 0x5A);
    try std.testing.expectEqual(allocs_before + 1, env.total_allocations);
    try std.testing.expectEqual(@as(?*SlabHeader, null), arena.spare_slab);
    try std.testing.expectEqual(@as(?*SlabHeader, spare), arena.current_slab);

    arena.deinit(ops);
    try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
}

const FuzzOracle = struct {
    const OracleError = Allocator.Error || error{
        TestExpectedEqual,
        TestUnexpectedResult,
        AllocationOutOfSlabBounds,
    };
    const Allocator = std.mem.Allocator;

    const LiveAlloc = struct {
        ptr: [*]u8,
        len: usize,
        alignment: usize,
        seed_byte: u8,
    };

    const SavedScope = struct {
        mark: Mark,
        live_len: usize,
    };

    fn verifyBytePattern(a: LiveAlloc) OracleError!void {
        for (0..a.len) |i| {
            const expected: u8 = a.seed_byte ^ @as(u8, @truncate(i *% 31));
            try std.testing.expectEqual(expected, a.ptr[i]);
        }
    }

    fn verifyInsideSomeLiveSlab(env: anytype, addr: usize, len: usize) OracleError!void {
        const end = addr + len;
        var it = env.allocation_map.iterator();
        while (it.next()) |entry| {
            const slab_base = @intFromPtr(entry.key_ptr.*);
            const payload_lo = slab_base + @sizeOf(SlabHeader);
            const slab_hi = slab_base + entry.value_ptr.size;
            if (addr >= payload_lo and end <= slab_hi) {
                return;
            }
        }
        return error.AllocationOutOfSlabBounds;
    }

    fn runSequence(bytes: []const u8) OracleError!void {
        const utils = @import("utils.zig");
        var env = utils.TestEnv.init(std.testing.allocator);
        defer env.deinit();
        const ops = env.getOps();

        var arena = ScopedArena.init();
        defer arena.deinit(ops);

        var live = std.ArrayList(LiveAlloc).empty;
        defer live.deinit(std.testing.allocator);
        var scopes = std.ArrayList(SavedScope).empty;
        defer scopes.deinit(std.testing.allocator);

        var next_seed: u8 = 1;
        var i: usize = 0;
        while (i < bytes.len) {
            const op = bytes[i] % 10;
            i += 1;

            if (op < 6) {
                // Allocate with random alignment (1..4096) and varied size buckets
                // (zero, tiny, medium, near-slab-boundary, and oversized).
                const align_byte = if (i < bytes.len) bytes[i] else 0;
                i += 1;
                const size_lo: usize = if (i < bytes.len) bytes[i] else 0;
                i += 1;
                const size_hi: usize = if (i < bytes.len) bytes[i] else 0;
                i += 1;

                const align_shift: u6 = @intCast(align_byte % 13); // 1 .. 4096
                const alignment: usize = @as(usize, 1) << align_shift;
                const size: usize = switch (size_hi % 6) {
                    0 => 0,
                    1 => size_lo % 32,
                    2 => (size_lo % 256) + 1,
                    3 => (size_lo % 2048) + 1,
                    4 => default_slab_bytes -| @sizeOf(SlabHeader) -| (size_lo % 64),
                    else => default_slab_bytes + (size_lo % 512) + 1,
                };

                const ptr = arena.alloc(size, alignment, ops);
                const addr = @intFromPtr(ptr);
                try std.testing.expectEqual(@as(usize, 0), addr % alignment);

                if (size > 0) {
                    try verifyInsideSomeLiveSlab(&env, addr, size);
                    // Must not overlap any currently live allocation.
                    for (live.items) |prev| {
                        if (prev.len == 0) continue;
                        const prev_lo = @intFromPtr(prev.ptr);
                        const prev_hi = prev_lo + prev.len;
                        const disjoint = (addr + size <= prev_lo) or (prev_hi <= addr);
                        try std.testing.expect(disjoint);
                    }
                    const seed = next_seed;
                    next_seed +%= 7;
                    for (0..size) |bi| {
                        ptr[bi] = seed ^ @as(u8, @truncate(bi *% 31));
                    }
                    try live.append(std.testing.allocator, .{
                        .ptr = ptr,
                        .len = size,
                        .alignment = alignment,
                        .seed_byte = seed,
                    });
                }
            } else if (op == 6) {
                // Push a scope mark.
                try scopes.append(std.testing.allocator, .{
                    .mark = arena.mark(),
                    .live_len = live.items.len,
                });
            } else if (op == 7) {
                // Pop and reset to the most recent scope mark.
                if (scopes.pop()) |scope| {
                    for (live.items) |a| try verifyBytePattern(a);
                    arena.reset(scope.mark, ops);
                    live.shrinkRetainingCapacity(scope.live_len);
                    for (live.items) |a| try verifyBytePattern(a);
                }
            } else if (op == 8) {
                // Simulate a loop-iteration reset keeping the top scope mark active.
                if (scopes.items.len > 0) {
                    const top = scopes.items[scopes.items.len - 1];
                    for (live.items) |a| try verifyBytePattern(a);
                    arena.resetRetainingFirstSlab(top.mark, ops);
                    live.shrinkRetainingCapacity(top.live_len);
                    for (live.items) |a| try verifyBytePattern(a);
                    if (top.mark.slab == null and arena.current_slab != null) {
                        try std.testing.expectEqual(@as(?*SlabHeader, null), arena.current_slab.?.prev);
                    }
                }
            } else {
                // Full reset via deinit when no outer marks are expected to survive.
                for (live.items) |a| try verifyBytePattern(a);
                arena.deinit(ops);
                live.clearRetainingCapacity();
                scopes.clearRetainingCapacity();
                try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
            }

            // Every slab the host has handed out is on the active chain or is the one
            // spare slab, and the spare is never oversized.
            try std.testing.expectEqual(arena.heldSlabCount(), env.allocation_map.count());
            if (arena.spare_slab) |spare| {
                try std.testing.expect(spare.total_bytes <= max_slab_bytes);
            }
        }

        for (live.items) |a| try verifyBytePattern(a);
        arena.deinit(ops);
        try std.testing.expectEqual(@as(usize, 0), env.allocation_map.count());
    }
};

test "scoped arena randomized property sweep (bounds, alignment, non-overlap, retention, zero leaks)" {
    var prng = std.Random.DefaultPrng.init(0x5C09_ED42_1337_CAFE);
    const rand = prng.random();
    var buf: [256]u8 = undefined;
    for (0..400) |_| {
        rand.bytes(&buf);
        try FuzzOracle.runSequence(&buf);
    }
}
