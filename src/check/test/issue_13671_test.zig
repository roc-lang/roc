//! Regression test for issue 13671.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13671
//
// Interpolating a value whose type has a `to_str` method that does not return
// a `Str` (here it returns a `Try`) must not hint to convert it with
// `.to_str()`, because following that hint produces another type mismatch.

test "issue 13671: interpolating a value whose to_str returns a Try does not suggest .to_str()" {
    const source =
        \\Path := [Path(Str)].{
        \\    to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str = |Path(s)| Ok(s)
        \\}
        \\
        \\path : Path
        \\path = Path.Path("out.json")
        \\
        \\main = "${path}\n"
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    const rendered = try test_env.allocOneTypeProblemMsg("Type Mismatch");
    defer test_env.gpa.free(rendered);

    if (std.mem.find(u8, rendered, ".to_str()") != null) {
        std.debug.print("expected the report not to suggest `.to_str()`, but it was:\n{s}\n", .{rendered});
        return error.TestUnexpectedResult;
    }
}
