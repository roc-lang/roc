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
fn expectBranchesReportedAgainstAnnotation(source: []const u8, branch_count: usize, actual: []const u8, expected: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try std.testing.expectEqual(branch_count, try test_env.typeProblemCount());

    for (0..branch_count) |index| {
        const msg = try test_env.allocTypeProblemMsgAt(index, "Type Mismatch");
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

/// The checker reports exactly `expected`, in order. Each entry is everything
/// a report says apart from its title and source excerpt.
fn expectBranchReports(source: []const u8, expected: []const struct { headline: []const u8, details: []const u8 }) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try std.testing.expectEqual(expected.len, try test_env.typeProblemCount());

    for (expected, 0..) |report, index| {
        const msg = try test_env.allocTypeProblemMsgAt(index, "Type Mismatch");
        defer test_env.gpa.free(msg);

        const excerpt_start = std.mem.find(u8, msg, "\n```roc\n").?;
        const details_start = std.mem.find(u8, msg, "^\n\n").? + "^\n\n".len;
        try std.testing.expectEqualStrings(report.headline, msg["**Type Mismatch**\n".len..excerpt_start]);
        try std.testing.expectEqualStrings(report.details, std.mem.trimEnd(u8, msg[details_start..], "\n"));
    }
}

test "issue 9728: match branches that do not fit the expected type get no advice about agreeing" {
    try expectBranchReports(
        \\size : [Small, Large], U64 -> U64
        \\size = |kind, n| match kind {
        \\    Small => n.to_str()
        \\    Large => n.to_str()
        \\}
    , &.{
        .{
            .headline = "The first branch of this `match` does not have the type this `match` is expected to have.",
            .details =
            \\The first branch is:
            \\
            \\    Str
            \\
            \\But the `match` is expected to have the type:
            \\
            \\    U64
            ,
        },
        .{
            .headline = "The second branch of this `match` does not have the type this `match` is expected to have.",
            .details =
            \\The second branch is:
            \\
            \\    Str
            \\
            \\But the `match` is expected to have the type:
            \\
            \\    U64
            ,
        },
    });
}

test "issue 9728: branches that fit the expected type but disagree are compared with each other" {
    try expectBranchReports(
        \\pick : [Small, Medium, Large], U64 -> List(_)
        \\pick = |kind, n| match kind {
        \\    Small => [n]
        \\    Medium => [n]
        \\    Large => [n.to_str()]
        \\}
    , &.{.{
        .headline = "The third branch of this `match` does not match the previous branches.",
        .details =
        \\The third branch is:
        \\
        \\    List(Str)
        \\
        \\But the previous branches result in:
        \\
        \\    List(U64)
        \\
        \\All branches in a `match` must have compatible types.
        \\__Note:__ You can wrap branch values in a tag to make them compatible.
        \\To learn about tags, see <https://www.roc-lang.org/tutorial#tags>
        ,
    }});
}

test "issue 9728: a branch is compared only with the earlier branch that fits the expected type" {
    try expectBranchReports(
        \\pick : U64 -> List(_)
        \\pick = |n| if n > 10 n else if n > 5 [n] else [n.to_str()]
    , &.{
        .{
            .headline = "The first branch of this `if` does not have the type this `if` is expected to have.",
            .details =
            \\The first branch is:
            \\
            \\    U64
            \\
            \\But the `if` is expected to have the type:
            \\
            \\    List(_a)
            ,
        },
        .{
            .headline = "The third branch of this `if` does not match the previous branch that fits the expected type.",
            .details =
            \\The third branch is:
            \\
            \\    List(Str)
            \\
            \\But that branch results in:
            \\
            \\    List(U64)
            ,
        },
    });
}

test "issue 9728: a branch is compared only with the earlier branches that fit the expected type" {
    try expectBranchReports(
        \\pick : [A, B, C, D], U64 -> List(_)
        \\pick = |kind, n| match kind {
        \\    A => [n]
        \\    B => n
        \\    C => [n]
        \\    D => [n.to_str()]
        \\}
    , &.{
        .{
            .headline = "The second branch of this `match` does not have the type this `match` is expected to have.",
            .details =
            \\The second branch is:
            \\
            \\    U64
            \\
            \\But the `match` is expected to have the type:
            \\
            \\    List(_a)
            ,
        },
        .{
            .headline = "The fourth branch of this `match` does not match the previous branches that fit the expected type.",
            .details =
            \\The fourth branch is:
            \\
            \\    List(Str)
            \\
            \\But those branches result in:
            \\
            \\    List(U64)
            \\
            \\All branches in a `match` must have compatible types.
            \\__Note:__ You can wrap branch values in a tag to make them compatible.
            \\To learn about tags, see <https://www.roc-lang.org/tutorial#tags>
            ,
        },
    });
}
