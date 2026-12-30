//! Writing a type with K open tag unions in output positions does work
//! proportional to the size of the type: the occurrence counts that decide
//! whether each union's implicit openness is hidden come from one walk of
//! the type, so doubling K at most about doubles the writer's work.
const std = @import("std");
const TestEnv = @import("TestEnv.zig");

fn writerWorkForOpenOutputUnions(fields: usize) TestEnv.TestEnvError!usize {
    var source = std.Io.Writer.Allocating.init(std.testing.allocator);
    defer source.deinit();
    try source.writer.writeAll("f = |_| {\n");
    for (0..fields) |i| try source.writer.print("    a{d}: Ok({{}}),\n", .{i});
    try source.writer.writeAll("}\n");

    var env = try TestEnv.init("Test", source.written());
    defer env.deinit();
    try env.assertNoErrors();

    const before = env.type_writer.test_work;
    const rendered = try env.allocDefType(std.testing.allocator, "f");
    defer std.testing.allocator.free(rendered);
    // Every union's openness is implicit, so none of them shows a `..`.
    try std.testing.expect(std.mem.find(u8, rendered, "..") == null);
    return env.type_writer.test_work - before;
}

test "issue 13545: writing K open output tag unions does O(K) work" {
    const small = try writerWorkForOpenOutputUnions(20);
    const large = try writerWorkForOpenOutputUnions(40);
    if (large > 3 * small) {
        std.debug.print("type writer work: 20 unions {d}; 40 unions {d}\n", .{ small, large });
    }
    try std.testing.expect(large <= 3 * small);
}
