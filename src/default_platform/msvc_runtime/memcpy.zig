//! `memcpy` for an MSVC-ABI image without vcruntime.
//!
//! Like vcruntime's, each of these routines is its own archive member with a
//! strong definition: it takes precedence over compiler-rt's weak one, a link
//! that needs nothing else from this archive's compiler-rt member never loads
//! it, and an object that defines one of them itself does not collide with
//! the rest. A host that brings its own compiler-rt helpers, such as Rust's
//! `compiler_builtins`, would otherwise load both helper sets, whose weak
//! definitions `lld-link` rejects as duplicates.
//!
//! The implementations live in `src/fast_mem.zig`, built without builtin
//! recognition so their loops never become calls to themselves.

const fast_mem = @import("fast_mem");

comptime {
    @export(&fast_mem.memcpy, .{ .name = "memcpy", .linkage = .strong });
}
