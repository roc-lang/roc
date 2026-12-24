//! Regression tests for https://github.com/roc-lang/roc/issues/14182
//!
//! A missing method report shows the receiver's type as the program wrote it.
//! A number literal inside a record or tag is described without naming its
//! default type, so `Dec` never appears in the report.
const std = @import("std");
const TestEnv = @import("TestEnv.zig");

fn expectMissingMethodWithoutDec(source: []const u8, quoted_method_name: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    const rendered = try env.allocOneTypeProblemMsg("Missing Method");
    defer env.gpa.free(rendered);

    errdefer std.debug.print("unexpected missing method report:\n{s}\n", .{rendered});
    try std.testing.expect(std.mem.find(u8, rendered, quoted_method_name) != null);
    try std.testing.expect(std.mem.find(u8, rendered, "Dec") == null);
}

test "issue 14182: missing method on a record does not name its literal's default type" {
    try expectMissingMethodWithoutDec(
        \\x = { z: 2 }.foo()
    , "`foo`");
}

test "issue 14182: missing plus on records does not name their literals' default type" {
    try expectMissingMethodWithoutDec(
        \\x = { z: 2 } + { z: 3 }
    , "`plus`");
}

test "issue 14182: missing is_lt on records does not name their literals' default type" {
    try expectMissingMethodWithoutDec(
        \\x = { z: 2 } < { z: 3 }
    , "`is_lt`");
}

test "issue 14182: missing method on a tag does not name its literal's default type" {
    try expectMissingMethodWithoutDec(
        \\x = Ok(1).foo()
    , "`foo`");
}

test "issue 14182: missing method on a record does not name the default type of a literal bound to a name" {
    try expectMissingMethodWithoutDec(
        \\n = 2
        \\
        \\x = { z: n }.foo()
    , "`foo`");
}

test "issue 14182: missing where clause method does not name a record literal's default type" {
    try expectMissingMethodWithoutDec(
        \\describe : a -> Str where [a.d : a -> Str]
        \\describe = |value| value.d()
        \\
        \\x = describe({ id: 1.U64, z: 2 })
    , "`d`");
}
