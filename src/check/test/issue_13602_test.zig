//! Regression tests for issue 13602.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13602
//
// Passing a string literal where a function expects a `U64` reports a type
// mismatch that says plainly what was expected (`U64`) and what the argument
// actually is (`Str`), rather than the vague "The type was determined to be:".

test "issue 13602: string literal passed where U64 is expected names expected and actual types" {
    const source =
        \\height : U64 -> U64
        \\height = |n| n
        \\
        \\main = height("28")
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const rendered = try test_env.allocOneTypeProblemMsg("Type Mismatch");
    defer test_env.gpa.free(rendered);

    errdefer std.debug.print("report was:\n{s}\n", .{rendered});

    try std.testing.expect(std.mem.find(u8, rendered, "determined") == null);
    try std.testing.expect(std.mem.find(u8, rendered, "U64") != null);
    try std.testing.expect(std.mem.find(u8, rendered, "Str") != null);
}
