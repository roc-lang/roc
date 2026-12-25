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

test "a lost worker is blamed on the part it was running where workers report parts" {
    const gpa = std.testing.allocator;
    const result = try std.process.run(gpa, std.testing.io, .{ .argv = &.{ options.fixture_path, "parts" } });
    defer gpa.free(result.stdout);
    defer gpa.free(result.stderr);
    errdefer std.debug.print("fixture stderr:\n{s}\n", .{result.stderr});

    // Only the Windows pool's workers report which part they are running.
    // Elsewhere each spec runs in a forked child, and losing it says nothing
    // about its parts.
    const expected = if (builtin.os.tag == .windows)
        \\crashes: crash (pass, fail, pass)
        \\hangs: timeout (pass, timeout, not_run)
        \\passes: pass (pass, pass, pass)
        \\
    else
        \\crashes: crash (not_run, not_run, not_run)
        \\hangs: timeout (not_run, not_run, not_run)
        \\passes: pass (pass, pass, pass)
        \\
    ;
    try std.testing.expectEqualStrings(expected, result.stdout);
    try std.testing.expectEqual(std.process.Child.Term{ .exited = 0 }, result.term);
}
