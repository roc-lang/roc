//! Runs the built strategy-differential runner on a case that holds several
//! times the memory budget of a test process, and requires the runner to fail
//! that case by name with its peak RSS in the output.
//!
//! repro for https://github.com/roc-lang/roc/issues/12497

const std = @import("std");
const builtin = @import("builtin");
const runner_options = @import("runner_options");

const over_budget_case = "issue 12497: case holds four gibibytes";

/// Whether some line of `output` mentions RSS together with a number.
fn reportsRss(output: []const u8) bool {
    var lines = std.mem.splitScalar(u8, output, '\n');
    while (lines.next()) |line| {
        const at = std.ascii.findIgnoreCase(line, "rss") orelse continue;
        if (std.mem.findAny(u8, line[at..], "0123456789") != null) return true;
        if (std.mem.findAny(u8, line[0..at], "0123456789") != null) return true;
    }
    return false;
}

test "strategy differential fails an over-budget case by name with its peak RSS" {
    // The case needs a 64-bit Linux host, like the CI runners it stands for.
    if (builtin.os.tag != .linux or @sizeOf(usize) != 8) return error.SkipZigTest;

    const gpa = std.testing.allocator;
    const io = std.testing.io;

    // Children inherit this score, so a host that runs out of memory kills the
    // case instead of an unrelated process such as the CI runner's agent.
    try std.Io.Dir.cwd().writeFile(io, .{ .sub_path = "/proc/self/oom_score_adj", .data = "1000" });

    const result = try std.process.run(gpa, io, .{
        .argv = &.{ runner_options.runner_path, "--threads", "1", "--filter", over_budget_case },
    });
    defer gpa.free(result.stdout);
    defer gpa.free(result.stderr);
    errdefer std.debug.print("runner output:\n{s}{s}\n", .{ result.stdout, result.stderr });

    try std.testing.expect(result.term == .exited);
    try std.testing.expect(result.term.exited != 0);
    try std.testing.expect(std.mem.find(u8, result.stderr, over_budget_case) != null);
    if (!reportsRss(result.stderr)) {
        std.debug.print("the runner did not report the peak RSS of \"{s}\"\n", .{over_budget_case});
        return error.PeakRssNotReported;
    }
}
