//! `memset` for an MSVC-ABI image without vcruntime. See `memcpy.zig` for
//! why each of these routines is its own strong archive member.

const fast_mem = @import("fast_mem");

comptime {
    @export(&fast_mem.memset, .{ .name = "memset", .linkage = .strong });
}
