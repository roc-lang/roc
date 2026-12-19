//! The message an `e_expect_err` fails its `expect` with: the rendering of
//! the value it carries, framed by text naming the `?` expression. Post-check
//! lowering builds the frame around the runtime rendering, and the test
//! reporter takes it apart again, so both read the frame from here.

const std = @import("std");

/// The text that follows the rendered value.
pub const suffix = ")";

/// The text that precedes the rendered value, for the `?` expression whose
/// source is `snippet`. Caller owns the result.
pub fn prefix(allocator: std.mem.Allocator, snippet: []const u8) std.mem.Allocator.Error![]u8 {
    return std.fmt.allocPrint(
        allocator,
        "The `?` operator in `{s}` evaluated an `Err` inside an `expect`. The value was: Err(",
        .{snippet},
    );
}

/// The rendered value inside `message`, which was built for `snippet`.
/// Returns null when `message` is not such a message.
pub fn rendering(allocator: std.mem.Allocator, message: []const u8, snippet: []const u8) std.mem.Allocator.Error!?[]const u8 {
    const expected_prefix = try prefix(allocator, snippet);
    defer allocator.free(expected_prefix);
    if (!std.mem.startsWith(u8, message, expected_prefix)) return null;
    const rest = message[expected_prefix.len..];
    if (!std.mem.endsWith(u8, rest, suffix)) return null;
    return rest[0 .. rest.len - suffix.len];
}

test "rendering inverts the frame" {
    const allocator = std.testing.allocator;
    const framed_prefix = try prefix(allocator, "f(x)?");
    defer allocator.free(framed_prefix);
    const message = try std.mem.concat(allocator, u8, &.{ framed_prefix, "Bad(\")\")", suffix });
    defer allocator.free(message);
    try std.testing.expectEqualStrings("Bad(\")\")", (try rendering(allocator, message, "f(x)?")).?);
    try std.testing.expectEqual(@as(?[]const u8, null), try rendering(allocator, message, "g(x)?"));
}
