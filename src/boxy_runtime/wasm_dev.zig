//! The wasm fast dev link's support object. Export both sets of entry
//! points over one builtins module so they share its private helpers and
//! the function pointers in its symbol-backed host operations.

const runtime = @import("static_lib.zig");
const registry = @import("builtins").builtin_registry;

pub const roc_host_role = runtime.roc_host_role;
pub const roc_wasm_stack_checks = @import("wasm_dev_options").stack_checks;
pub const panic = runtime.panic;
pub const std_options_elf_debug_info_search_paths = runtime.std_options_elf_debug_info_search_paths;
pub const std_options_debug_io = runtime.std_options_debug_io;
pub const std_options_debug_threaded_io = runtime.std_options_debug_threaded_io;
pub const std_options = runtime.std_options;

comptime {
    // Both sets of exports must leave the runtime symbols to the platform.
    // Checking the role also analyzes the runtime root's roc_desc_* exports.
    @import("std").debug.assert(roc_host_role == .platform);
    registry.exportOverflowWrappers();
    registry.exportWrappers(.all_linked);
}
