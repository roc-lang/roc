//! Zig's stock test runner with stack-trace capture controlled by Roc's
//! `-Ddebug-gpa-traces` option, and `page_size_max` from shim_io.
//!
//! `std.testing.allocator` uses Zig's leak-checking SafeAllocator. Capturing
//! allocation stack traces through Mach-O/DWARF can dominate
//! allocation-heavy test runtime on macOS arm64. The default remains traceless
//! while preserving leak, double-free, and safety checks; pass
//! `-Ddebug-gpa-traces` when allocation sites are needed for diagnosis.
//!
//! Zig exposes this through the root module's global `allow_stack_tracing`
//! option, so the default also suppresses panic and error-return stack traces
//! in unit-test binaries. The opt-in flag restores all of those traces.

const std = @import("std");
const build_options = @import("build_options");
const default_test_runner = @import("zig_default_test_runner");
const shim_io = @import("shim_io");

/// Inherit Zig's stock test-runner options and only override stack tracing and
/// the largest page size (see `shim_io.page_size_max`).
pub const std_options: std.Options = options: {
    var options = default_test_runner.std_options;
    options.allow_stack_tracing = build_options.debug_gpa_traces;
    options.page_size_max = shim_io.page_size_max;
    break :options options;
};

/// The name of the test function currently running, for death tests
/// (`src/base/death_test.zig`).
pub fn currentTestName() []const u8 {
    return default_test_runner.current_test_name;
}

/// Whether this process is a death-test child started by
/// `src/base/death_test.zig`.
pub fn isDeathTestChild() bool {
    return default_test_runner.isDeathTestChild();
}

/// The directory a test writes scratch files under (`src/cli/test/util.zig`).
pub fn rocTestScratchRoot() []const u8 {
    return default_test_runner.scratchRoot();
}

/// Delegate test discovery, execution, and reporting to Zig's stock runner.
pub fn main(init: std.process.Init.Minimal) void {
    default_test_runner.main(init);
}
