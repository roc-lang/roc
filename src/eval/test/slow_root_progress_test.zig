//! Tests that compile-time evaluation names each constant that runs long
//! while it runs, over checked programs built from Roc source.

const std = @import("std");
const eval = @import("eval");

const Inspected = eval.Inspected;

const Output = struct {
    bytes: std.ArrayList(u8) = .empty,
    failed: bool = false,

    fn write(raw: ?*anyopaque, line: []const u8) void {
        const self: *Output = @ptrCast(@alignCast(raw.?));
        self.bytes.appendSlice(std.testing.allocator, line) catch {
            self.failed = true;
        };
    }
};

/// Evaluate many quick constants and one slow one that starts after them,
/// when the reporter has no root to watch, and collect the progress lines.
fn progressLines(output: *Output, threshold_ns: u64) (Inspected.Error || error{TestExpectedEqual})!void {
    const allocator = std.testing.allocator;
    var parsed = try Inspected.parseProgram(allocator, .module,
        \\module [slow]
        \\count : U64, U64 -> U64
        \\count = |left, sum| if left == 0 sum else count(left - 1, sum + left % 7)
        \\quick0 : U64
        \\quick0 = count(1, 0)
        \\quick1 : U64
        \\quick1 = count(2, quick0)
        \\quick2 : U64
        \\quick2 = count(3, quick1)
        \\slow : U64
        \\slow = count(40000000, quick2)
    , &.{}, .{
        .io = std.testing.io,
        .roots = .published_only,
        .slow_root_progress = .{
            .threshold_ns = threshold_ns,
            .period_ns = threshold_ns,
            .stderr = .{ .context = output, .write = Output.write },
        },
    });
    defer parsed.deinit(allocator);
    try std.testing.expectEqual(@as(usize, 0), parsed.checker.problems.problems.items.len);
}

test "a constant that runs long is named while it runs" {
    var output: Output = .{};
    defer output.bytes.deinit(std.testing.allocator);
    try progressLines(&output, std.time.ns_per_ms);
    try std.testing.expect(!output.failed);
    try std.testing.expect(std.mem.find(u8, output.bytes.items, "Evaluating `slow = count(40000000, quick2)` at compile time") != null);
}

test "no constant is named before it has run for the threshold" {
    var output: Output = .{};
    defer output.bytes.deinit(std.testing.allocator);
    try progressLines(&output, 100 * std.time.ns_per_hour);
    try std.testing.expect(!output.failed);
    try std.testing.expectEqualStrings("", output.bytes.items);
}
