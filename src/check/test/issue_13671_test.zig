//! Regression tests for issue 13671.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13671
//
// A value used where a `Str` is needed gets a hint naming a method that
// converts it: `.to_str()` when that gives a `Str`, and the call followed by
// handling its `Err` case when it gives a `Try` whose `Ok` holds a `Str`.
// Without a `to_str` method, `try_to_str` and then `to_str_try` are looked
// for. A method whose call would not give a `Str` that way is never
// suggested.

const try_hint = "**Hint:** Convert it to a `Str` with `.to_str()`, then handle the `Err` case.";
const str_hint = "**Hint:** Convert it to a `Str` with `.to_str()`.";

/// The hint line of `env`'s sole type problem, a type mismatch, or null when
/// the report has none.
fn expectHint(env: *TestEnv, expected: ?[]const u8) TestEnv.TestEnvError!void {
    const rendered = try env.allocOneTypeProblemMsg("Type Mismatch");
    defer env.gpa.free(rendered);

    const hint: ?[]const u8 = if (std.mem.find(u8, rendered, "**Hint:**")) |start|
        std.mem.trimEnd(u8, rendered[start .. std.mem.findScalarPos(u8, rendered, start, '\n') orelse rendered.len], " ")
    else
        null;
    if (expected) |expected_hint| {
        if (hint == null or !std.mem.eql(u8, hint.?, expected_hint)) {
            std.debug.print("expected the hint:\n{s}\nbut the report was:\n{s}\n", .{ expected_hint, rendered });
            return error.TestUnexpectedResult;
        }
    } else if (hint != null) {
        std.debug.print("expected no hint, but the report was:\n{s}\n", .{rendered});
        return error.TestUnexpectedResult;
    }
}

/// Check `methods`, the body of a `Path` type's method block, with a `Path`
/// value interpolated into a string.
fn expectInterpolationHint(comptime methods: []const u8, expected: ?[]const u8) TestEnv.TestEnvError!void {
    const source =
        "Path := [Path(Str)].{\n" ++ methods ++ "\n}\n" ++
        \\
        \\path : Path
        \\path = Path.Path("out.json")
        \\
        \\main = "${path}\n"
        ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try expectHint(&test_env, expected);
}

test "issue 13671: to_str returning a Try suggests calling it and handling the Err case" {
    try expectInterpolationHint(
        \\    to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str = |Path(s)| Ok(s)
    , try_hint);
}

test "issue 13671: the Try's error type does not matter" {
    try expectInterpolationHint(
        \\    to_str : Path -> Try(Str, U64)
        \\    to_str = |Path(s)| Ok(s)
    , try_hint);
    try expectInterpolationHint(
        \\    to_str : Path -> Try(Str, Str)
        \\    to_str = |Path(s)| Ok(s)
    , try_hint);
    try expectInterpolationHint(
        \\    to_str : Path -> Try(Str, e)
        \\    to_str = |Path(s)| Ok(s)
    , try_hint);
}

test "issue 13671: to_str returning Str suggests calling it" {
    try expectInterpolationHint(
        \\    to_str : Path -> Str
        \\    to_str = |Path(s)| s
    , str_hint);
}

test "issue 13671: to_str passed where Str is needed gets the same hint" {
    const source =
        \\Path := [Path(Str)].{
        \\    to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str = |Path(s)| Ok(s)
        \\}
        \\
        \\path : Path
        \\path = Path.Path("out.json")
        \\
        \\main = Str.concat("file: ", path)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try expectHint(&test_env, try_hint);
}

test "issue 13671: methods defined after the use are read from their solved types" {
    const later = struct {
        fn check(comptime methods: []const u8, expected: ?[]const u8) TestEnv.TestEnvError!void {
            const source =
                \\main = "${path}\n"
                \\
                \\path = Path.Path("out.json")
                \\
                \\Path := [Path(Str)].{
                \\
            ++ methods ++ "\n}\n";
            var test_env = try TestEnv.init("Test", source);
            defer test_env.deinit();
            try expectHint(&test_env, expected);
        }
    };
    try later.check("    to_str = |Path.Path(s)| s", str_hint);
    try later.check("    to_str = |Path.Path(s)| Str.count_utf8_bytes(s)", null);
    // Without an annotation, `Ok(s)` is a tag union rather than a `Try`.
    try later.check("    to_str = |Path.Path(s)| Ok(s)", null);
    try later.check(
        \\    to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str = |Path(s)| Ok(s)
    , try_hint);
    try later.check(
        \\    try_to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    try_to_str = |Path(s)| Ok(s)
    , "**Hint:** Convert it to a `Str` with `.try_to_str()`, then handle the `Err` case.");
}

test "issue 13671: without to_str, try_to_str is suggested" {
    try expectInterpolationHint(
        \\    try_to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    try_to_str = |Path(s)| Ok(s)
    , "**Hint:** Convert it to a `Str` with `.try_to_str()`, then handle the `Err` case.");
}

test "issue 13671: without to_str, to_str_try is suggested" {
    try expectInterpolationHint(
        \\    to_str_try : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str_try = |Path(s)| Ok(s)
    , "**Hint:** Convert it to a `Str` with `.to_str_try()`, then handle the `Err` case.");
}

test "issue 13671: a fallback method returning Str is suggested without the Err case" {
    try expectInterpolationHint(
        \\    to_str_try : Path -> Str
        \\    to_str_try = |Path(s)| s
    , "**Hint:** Convert it to a `Str` with `.to_str_try()`.");
}

test "issue 13671: try_to_str is preferred over to_str_try" {
    try expectInterpolationHint(
        \\    to_str_try : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str_try = |Path(s)| Ok(s)
        \\
        \\    try_to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    try_to_str = |Path(s)| Ok(s)
    , "**Hint:** Convert it to a `Str` with `.try_to_str()`, then handle the `Err` case.");
}

test "issue 13671: an unusable try_to_str leaves to_str_try" {
    try expectInterpolationHint(
        \\    try_to_str : Path -> Try(U64, [InvalidStr(U64)])
        \\    try_to_str = |_| Ok(0)
        \\
        \\    to_str_try : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str_try = |Path(s)| Ok(s)
    , "**Hint:** Convert it to a `Str` with `.to_str_try()`, then handle the `Err` case.");
}

test "issue 13671: to_str is preferred over the fallback spellings" {
    try expectInterpolationHint(
        \\    to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str = |Path(s)| Ok(s)
        \\
        \\    try_to_str : Path -> Str
        \\    try_to_str = |Path(s)| s
    , try_hint);
}

test "issue 13671: an unusable to_str suggests no method" {
    // The fallback spellings are looked for only when `to_str` is absent.
    try expectInterpolationHint(
        \\    to_str : Path -> U64
        \\    to_str = |_| 0
        \\
        \\    try_to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    try_to_str = |Path(s)| Ok(s)
    , null);
}

test "issue 13671: a Try whose Ok type is not Str is not suggested" {
    try expectInterpolationHint(
        \\    to_str : Path -> Try(U64, [InvalidStr(U64)])
        \\    to_str = |_| Ok(0)
    , null);
}

test "issue 13671: a to_str taking more than the value is not suggested" {
    try expectInterpolationHint(
        \\    to_str : Path, Str -> Str
        \\    to_str = |Path(s), sep| Str.concat(s, sep)
    , null);
}

test "issue 13671: a to_str taking another type is not suggested" {
    try expectInterpolationHint(
        \\    to_str : Str -> Str
        \\    to_str = |s| s
    , null);
}

test "issue 13671: unusable fallback spellings leave the define-to_str hint" {
    try expectInterpolationHint(
        \\    try_to_str : Path, Str -> Try(Str, [InvalidStr(U64)])
        \\    try_to_str = |Path(s), _| Ok(s)
    , "**Hint:** This type has no `to_str` method. Give it one to convert its values to a `Str`, or use `Str.inspect` to get a representation of a value for debugging.");
}

/// Check `methods`, the body of the method block of a `Path` type declared in
/// another module, with a `Path` value interpolated into a string.
fn expectImportedInterpolationHint(comptime methods: []const u8, expected: ?[]const u8) TestEnv.TestEnvError!void {
    var path_module = try TestEnv.init("Path", "Path := [Path(Str)].{\n" ++ methods ++
        \\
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
    try expectHint(&test_env, expected);
}

test "issue 13671: imported types get the same hints" {
    try expectImportedInterpolationHint(
        \\    to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str = |Path(s)| Ok(s)
    , try_hint);
    try expectImportedInterpolationHint(
        \\    to_str = |Path.Path(s)| s
    , str_hint);
    try expectImportedInterpolationHint(
        \\    to_str_try : Path -> Try(Str, [InvalidStr(U64)])
        \\    to_str_try = |Path(s)| Ok(s)
        \\
        \\    try_to_str : Path -> Try(Str, [InvalidStr(U64)])
        \\    try_to_str = |Path(s)| Ok(s)
    , "**Hint:** Convert it to a `Str` with `.try_to_str()`, then handle the `Err` case.");
    try expectImportedInterpolationHint(
        \\    to_str : Path -> Try(U64, [InvalidStr(U64)])
        \\    to_str = |_| Ok(0)
    , null);
    try expectImportedInterpolationHint(
        \\    to_str : Str -> Str
        \\    to_str = |s| s
    , null);
}
