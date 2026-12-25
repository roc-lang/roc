//! Regression tests for issue 9728.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/9728
//
// A branch that does not have the annotated type is reported against that
// annotated type. The report must not attribute the annotated type to the
// earlier branches, whose own type can be a different one.

/// Every branch in `source` has the type `actual`, while the annotation says
/// `expected`. Each branch gets a report that shows both types, and since the
/// branches all agree with each other, no report blames an earlier branch.
fn expectBranchesReportedAgainstAnnotation(source: []const u8, branch_count: usize, actual: []const u8, expected: []const u8) !void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try std.testing.expectEqual(branch_count, try test_env.typeProblemCount());

    for (0..branch_count) |index| {
        const msg = try test_env.allocTypeProblemMsgAt(index);
        defer test_env.gpa.free(msg);

        errdefer std.debug.print("report for branch {d}:\n{s}\n", .{ index + 1, msg });

        // Types are displayed on their own indented lines.
        try std.testing.expect(std.mem.find(u8, msg, actual) != null);
        try std.testing.expect(std.mem.find(u8, msg, expected) != null);
        try std.testing.expect(std.mem.find(u8, msg, "previous branch") == null);
    }
}

test "issue 9728: if branches that agree with each other are reported against the annotation" {
    try expectBranchesReportedAgainstAnnotation(
        \\size : U64 -> U64
        \\size = |n| if n > 10 n.to_str() else n.to_str()
    , 2, "\n    Str\n", "\n    U64\n");
}

test "issue 9728: match branches that agree with each other are reported against the annotation" {
    try expectBranchesReportedAgainstAnnotation(
        \\size : [Small, Medium, Large], U64 -> U64
        \\size = |kind, n| match kind {
        \\    Small => n.to_str()
        \\    Medium => n.to_str()
        \\    Large => n.to_str()
        \\}
    , 3, "\n    Str\n", "\n    U64\n");
}
