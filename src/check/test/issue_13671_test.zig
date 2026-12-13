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

test "issue 13671: interpolating a value whose to_str returns a Try suggests Str.inspect" {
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

    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "use `Str.inspect`.");
}

test "issue 13671: to_str that takes more than the value does not suggest .to_str()" {
    const source =
        \\Path := [Path(Str)].{
        \\    to_str : Path, Str -> Str
        \\    to_str = |Path(s), sep| Str.concat(s, sep)
        \\}
        \\
        \\path : Path
        \\path = Path.Path("out.json")
        \\
        \\main = "${path}\n"
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "use `Str.inspect`.");
}

test "issue 13671: annotated to_str returning Str still suggests .to_str()" {
    const source =
        \\Path := [Path(Str)].{
        \\    to_str : Path -> Str
        \\    to_str = |Path.Path(s)| s
        \\}
        \\
        \\path : Path
        \\path = Path.Path("out.json")
        \\
        \\main = "${path}\n"
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "`.to_str()`");
}

test "issue 13671: unannotated to_str returning Str still suggests .to_str()" {
    const source =
        \\main = "${path}\n"
        \\
        \\path = Path.Path("out.json")
        \\
        \\Path := [Path(Str)].{
        \\    to_str = |Path.Path(s)| s
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "`.to_str()`");
}

test "issue 13671: imported type whose to_str returns a Try suggests Str.inspect" {
    var path_module = try TestEnv.init("Path",
        \\Path := [Path(Str)].{
        \\    to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str = |Path(s)| Ok(s)
        \\
        \\    from_str : Str -> Path
        \\    from_str = |s| Path(s)
        \\}
    );
    defer path_module.deinit();
    try path_module.assertNoErrors();

    var test_env = try TestEnv.initWithImport("Test",
        \\import Path
        \\
        \\main = "${Path.from_str("out.json")}\n"
    , "Path", &path_module);
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "use `Str.inspect`.");
}

test "issue 13671: imported type whose to_str returns Str suggests .to_str()" {
    var path_module = try TestEnv.init("Path",
        \\Path := [Path(Str)].{
        \\    to_str = |Path.Path(s)| s
        \\
        \\    from_str : Str -> Path
        \\    from_str = |s| Path(s)
        \\}
    );
    defer path_module.deinit();
    try path_module.assertNoErrors();

    var test_env = try TestEnv.initWithImport("Test",
        \\import Path
        \\
        \\main = "${Path.from_str("out.json")}\n"
    , "Path", &path_module);
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "`.to_str()`");
}
