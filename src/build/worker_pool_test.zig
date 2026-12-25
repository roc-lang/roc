//! Tests of the test harness's process pool that need real worker processes.

const std = @import("std");
const builtin = @import("builtin");
const options = @import("worker_pool_test_options");

test "issue 11653: a crashed or hung worker costs the pool only the spec it was running" {
    const gpa = std.testing.allocator;
    const result = try std.process.run(gpa, std.testing.io, .{ .argv = &.{options.fixture_path} });
    defer gpa.free(result.stdout);
    defer gpa.free(result.stderr);
    errdefer std.debug.print("fixture stderr:\n{s}\n", .{result.stderr});

    try std.testing.expectEqualStrings(
        \\first: pass
        \\crashes: crash
        \\after_crash: pass
        \\hangs: timeout
        \\after_hang: pass
        \\
    , result.stdout);
    try std.testing.expectEqual(std.process.Child.Term{ .exited = 0 }, result.term);
}

/// Tests of workers that stay alive across specs, which only the Windows pool has.
pub const persistent_worker_tests = if (builtin.os.tag == .windows) struct {
    test "a lost persistent worker is blamed on the part it was running" {
        const gpa = std.testing.allocator;
        const result = try std.process.run(gpa, std.testing.io, .{ .argv = &.{ options.fixture_path, "parts" } });
        defer gpa.free(result.stdout);
        defer gpa.free(result.stderr);
        errdefer std.debug.print("fixture stderr:\n{s}\n", .{result.stderr});

        try std.testing.expectEqualStrings(
            \\crashes: crash (pass, fail, pass)
            \\hangs: timeout (pass, timeout, not_run)
            \\passes: pass (pass, pass, pass)
            \\
        , result.stdout);
        try std.testing.expectEqual(std.process.Child.Term{ .exited = 0 }, result.term);
    }
} else struct {};
