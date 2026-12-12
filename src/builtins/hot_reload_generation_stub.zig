//! Prebuilt object defining the zero-returning `roc_hot_reload_generation`
//! stub for every shim-free dev build (executables, archives, shared
//! libraries, and wasm outputs). Shim builds must not link this object
//! because each shim defines `roc_hot_reload_generation` itself; LLVM builds
//! emit the stub in the app object.
//!
//! This stub stays separate from `extern_static_lib.zig` (and gets its own
//! `UnitImage` in native fast dev links) because every link roots
//! `roc_hot_reload_generation` while the native support image is placed
//! whole. Putting the stub in the builtins would place unused builtins and
//! force the host to satisfy their system imports.

const std = @import("std");

pub const panic = std.debug.no_panic;

fn hotReloadGenerationStub() callconv(.c) u64 {
    return 0;
}

comptime {
    @export(&hotReloadGenerationStub, .{ .name = @import("shim_symbols.zig").roc_hot_reload_generation });
}
