//! Which Zig unit-test suites CI runs built for arm32 Linux, and in which
//! step. `build.zig` adds each suite it registers to the step `stepFor`
//! names, and MiniCI runs each step as a job of its own. A suite joins
//! `small_step` unless it is listed below, so a new suite runs for arm32
//! without an edit here.

const std = @import("std");
const modules = @import("modules.zig");
const zig_test_suites = @import("zig_test_suites.zig");

/// Runs every suite listed neither in `large_steps` nor in `left_out`.
pub const small_step = "run-test-arm32-unit";

/// A step for a suite that needs a large binary.
pub const LargeStep = struct {
    name: []const u8,
    /// The suffix after `run-test-zig-`.
    suite: []const u8,
};

/// Compiling one of these binaries for arm32 takes 13 GB or more. Each has a
/// step of its own, so that no two of them compile at once.
pub const large_steps = [_]LargeStep{
    .{ .name = "run-test-arm32-unit-lsp", .suite = "module-lsp" },
    .{ .name = "run-test-arm32-unit-lsp-integration", .suite = "module-lsp_integration" },
    .{ .name = "run-test-arm32-unit-glue", .suite = "module-glue" },
};

/// A suite CI does not run for arm32.
pub const LeftOut = struct {
    /// The suffix after `run-test-zig-`.
    suite: []const u8,
    reason: []const u8,
};

const compiler_binary = "its binary needs an arm32 `roc`, one more 17 GB compile, which CI leaves out to save time";

/// Every suite CI does not run for arm32. The tests below check that each one
/// exists; a suite `build.zig` registers for other targets only must be added
/// here by hand.
pub const left_out = [_]LeftOut{
    // Suites with tests that assume a 64-bit host, or do not fit in a 32-bit one.
    .{ .suite = "module-unbundle", .reason = "one test skips a tar entry larger than usize holds, and std.Io.Reader's discard overflows" },
    .{ .suite = "module-eval", .reason = "8 tests build 64-bit data, and 12 need bytebox to reserve 4 GiB of wasm memory" },
    .{ .suite = "module-compile", .reason = "takes over an hour under qemu; some tests assume a 64-bit host; and in a long run the Debug test allocator, which keeps freed blocks mapped, leaves no room for a 64 MiB thread stack" },
    .{ .suite = "snapshot-tool", .reason = "its four workers each map 256 MiB of shared memory per REPL input, which does not fit in a 32-bit address space" },
    // Suites whose binary contains `roc`. They run by hand.
    .{ .suite = "builtin-doc", .reason = compiler_binary },
    .{ .suite = "cli-main", .reason = compiler_binary },
    .{ .suite = "checked-root-graph", .reason = compiler_binary },
    .{ .suite = "lir-inline", .reason = compiler_binary ++ "; one test reads LLVM IR of a 64-bit host, and one needs bytebox to reserve 4 GiB of wasm memory" },
    .{ .suite = "trmc-lir", .reason = compiler_binary },
    .{ .suite = "rc-conformance", .reason = compiler_binary },
    // Tests that qemu cannot run.
    .{ .suite = "default-platform-realloc", .reason = "it traces a child process, and qemu-arm-static has no ptrace" },
    // Suites `build.zig` registers for some targets only, not for arm32.
    .{ .suite = "fx-platform", .reason = "registered only for the build machine's architecture" },
    .{ .suite = "http-header-decoder-platform", .reason = "registered only for the build machine's architecture" },
    .{ .suite = "json-decoder-platform", .reason = "registered only for the build machine's architecture" },
    // Tests of tools that run on the build machine, so no arm32 binary exists.
    .{ .suite = "machine-code-shim-archive", .reason = "tests a build tool" },
    .{ .suite = "archive-member-names", .reason = "tests a build tool" },
    .{ .suite = "minici", .reason = "tests a build tool" },
};

/// The step that runs the suite `run-test-zig-<suffix>` for arm32, or null if
/// the suite is left out.
pub fn stepFor(suffix: []const u8) ?[]const u8 {
    for (left_out) |entry| {
        if (std.mem.eql(u8, entry.suite, suffix)) return null;
    }
    for (large_steps) |step| {
        if (std.mem.eql(u8, step.suite, suffix)) return step.name;
    }
    return small_step;
}

fn isSuite(suffix: []const u8) bool {
    if (zig_test_suites.find(suffix) != null) return true;
    const prefix = "module-";
    if (!std.mem.startsWith(u8, suffix, prefix)) return false;
    const module_type = std.meta.stringToEnum(modules.ModuleType, suffix[prefix.len..]) orelse return false;
    return module_type.info().tests != .no_tests;
}

test "every suite listed here exists and is listed once" {
    var seen: std.StringHashMapUnmanaged(void) = .empty;
    defer seen.deinit(std.testing.allocator);
    for (left_out) |entry| {
        try std.testing.expect(isSuite(entry.suite));
        try std.testing.expect(!(try seen.getOrPut(std.testing.allocator, entry.suite)).found_existing);
    }
    for (large_steps) |step| {
        try std.testing.expect(isSuite(step.suite));
        try std.testing.expect(!(try seen.getOrPut(std.testing.allocator, step.suite)).found_existing);
    }
}

test "stepFor puts an unlisted suite in the small step and a left-out one in none" {
    try std.testing.expectEqualStrings(small_step, stepFor("module-base").?);
    try std.testing.expectEqualStrings("run-test-arm32-unit-lsp", stepFor("module-lsp").?);
    try std.testing.expectEqual(null, stepFor("minici"));
}
