///! Root of the fx-open platform's isolated-effects host: the same host as
///! `host.zig`, whose process entry calls `roc_isolated_run` in place of the
///! app's entrypoint.
const host = @import("host.zig");

/// Read by `host.zig` to select the isolated-effects entry.
pub const isolated_effects = true;

pub const std_options_elf_debug_info_search_paths = host.std_options_elf_debug_info_search_paths;
pub const std_options_debug_io = host.std_options_debug_io;
pub const std_options_debug_threaded_io = host.std_options_debug_threaded_io;
pub const std_options = host.std_options;

comptime {
    _ = host;
}
