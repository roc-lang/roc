//! Deciding whether a value shape supports a derived codec visits each type
//! in the shape once. A chain of record aliases whose fields each name the
//! alias below twice has as many types as it has aliases, but a number of
//! paths that doubles with each one, so these shapes check only when a type
//! reached along several paths is visited once.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

const alias_count = 40;

/// `A0 : { p : I64, q : I64 }`, then `Ai : { p : A(i-1), q : A(i-1) }`,
/// followed by `use`, where `Top` names the last alias.
fn sharedAliasSource(allocator: std.mem.Allocator, use: []const u8) std.mem.Allocator.Error![]u8 {
    var source: std.ArrayList(u8) = .empty;
    errdefer source.deinit(allocator);
    try source.appendSlice(allocator, "A0 : { p : I64, q : I64 }\n");
    for (1..alias_count) |i| {
        try source.print(allocator, "A{d} : {{ p : A{d}, q : A{d} }}\n", .{ i, i - 1, i - 1 });
    }
    try source.print(allocator, "Top : A{d}\n", .{alias_count - 1});
    try source.appendSlice(allocator, use);
    return source.toOwnedSlice(allocator);
}

fn expectChecks(use: []const u8) TestEnv.TestEnvError!void {
    const source = try sharedAliasSource(std.testing.allocator, use);
    defer std.testing.allocator.free(source);
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "a derived encoder checks a record whose fields share their types" {
    try expectChecks(
        \\encode : Top -> Str
        \\encode = |top| Json.to_str(top)
    );
}

test "a derived parser checks a record whose fields share their types" {
    try expectChecks(
        \\decode : Str -> Try(Top, _)
        \\decode = |str| Json.parse(str)
    );
}
