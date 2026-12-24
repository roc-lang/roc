//! Regression tests for https://github.com/roc-lang/roc/issues/13778
//!
//! A list pattern whose elements have incompatible types is rejected, so it is
//! never related to the value matched against it. That value keeps its own type,
//! and the report about the elements is not withdrawn as a consequence of the
//! value being erroneous.
const TestEnv = @import("TestEnv.zig");

fn expectTypeErrorTitles(source: []const u8, expected: []const []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertTypeErrorTitles(expected);
}

test "issue 13778: mismatched list pattern elements are reported when a local name is matched" {
    var env = try TestEnv.init("Test",
        \\g = || {
        \\    s = []
        \\    match s {
        \\        [A, {}] => 0.I64
        \\        _ => 1.I64
        \\    }
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeErrorMsg(
        \\**Type Mismatch**
        \\The two elements in this list have incompatible types.
        \\```roc
        \\        [A, {}] => 0.I64
        \\```
        \\            ^^
        \\
        \\The first element has this type:
        \\
        \\    [A]
        \\
        \\However, the second element has this type:
        \\
        \\    {}
        \\
        \\All elements in a list must have compatible types.
        \\__Note:__ You can wrap each element in a tag to make them compatible.
        \\To learn about tags, see <https://www.roc-lang.org/tutorial#tags>
        \\
        \\
    );
}

test "issue 13778: mismatched elements of a nested list pattern are reported" {
    try expectTypeErrorTitles(
        \\g = || {
        \\    s = []
        \\    match s {
        \\        [[A, {}]] => 0.I64
        \\        _ => 1.I64
        \\    }
        \\}
    , &.{"Type Mismatch"});
}

test "issue 13778: mismatched list pattern elements are reported when a record's field is matched" {
    try expectTypeErrorTitles(
        \\g = |r| {
        \\    s = r.items
        \\    match s {
        \\        [A, {}] => 0.I64
        \\        _ => 1.I64
        \\    }
        \\}
    , &.{"Type Mismatch"});
}

test "issue 13778: every match on one name reports its own mismatched list pattern elements" {
    try expectTypeErrorTitles(
        \\g = || {
        \\    s = []
        \\    a = match s {
        \\        [A, {}] => 0.I64
        \\        _ => 1.I64
        \\    }
        \\    b = match s {
        \\        [B, (_, _)] => 0.I64
        \\        _ => 1.I64
        \\    }
        \\    a + b
        \\}
    , &.{ "Type Mismatch", "Type Mismatch" });
}

test "issue 13778: a value matched by a rejected list pattern keeps its type for later uses" {
    try expectTypeErrorTitles(
        \\g = || {
        \\    s = []
        \\    v = match s {
        \\        [A, {}] => 0.I64
        \\        _ => 1.I64
        \\    }
        \\    t : Str
        \\    t = s
        \\    (t, v)
        \\}
    , &.{ "Type Mismatch", "Type Mismatch" });
}
