//! Regression tests for https://github.com/roc-lang/roc/issues/13778
//!
//! A list pattern whose elements have incompatible types is rejected, so it is
//! never related to the value matched against it. That value keeps its own type,
//! and the report about the elements is not withdrawn as a consequence of the
//! value being erroneous. The same holds for the names that alternatives share:
//! neither a rejected alternative's names nor a conflict between two valid
//! alternatives' names makes the matched value erroneous.
const TestEnv = @import("TestEnv.zig");

fn expectTypeErrorTitles(source: []const u8, expected: []const []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertTypeErrorTitles(expected);
}

test "issue 13778: mismatched list pattern elements are reported when a local name is matched" {
    var env = try TestEnv.init("Test",
        \\g = |r| {
        \\    s = r.items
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
        \\g = |r| {
        \\    s = r.items
        \\    match s {
        \\        [[A, {}]] => 0.I64
        \\        _ => 1.I64
        \\    }
        \\}
    , &.{"Type Mismatch"});
}

test "issue 13778: every match on one name reports its own mismatched list pattern elements" {
    try expectTypeErrorTitles(
        \\g = |r| {
        \\    s = r.items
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
        \\g = |r| {
        \\    s = r.items
        \\    v = match s {
        \\        [A, {}] => 0.I64
        \\        _ => 1.I64
        \\    }
        \\    (Str.concat(s, ""), List.len(s), v)
        \\}
    , &.{ "Type Mismatch", "Type Mismatch" });
}

test "issue 13778: a rejected first alternative's name is not related to a valid alternative's" {
    try expectTypeErrorTitles(
        \\g = |r| {
        \\    s = r.items
        \\    match s {
        \\        [A, {}, x] | [x, ..] => x
        \\        _ => A
        \\    }
        \\}
    , &.{"Type Mismatch"});
}

test "issue 13778: a rejected later alternative's name is not related to a valid alternative's" {
    try expectTypeErrorTitles(
        \\g = |r| {
        \\    s = r.items
        \\    match s {
        \\        [x, ..] | [A, {}, x] => x
        \\        _ => A
        \\    }
        \\}
    , &.{"Type Mismatch"});
}

test "issue 13778: names of the valid alternatives after a rejected one are still related" {
    try expectTypeErrorTitles(
        \\g = |r| {
        \\    s = r.items
        \\    match s {
        \\        ([A, {}], x, _) | (_, x, {}) | (_, 1.U8, x) => 0.I64
        \\        _ => 1.I64
        \\    }
        \\}
    , &.{ "Type Mismatch", "Type Mismatch" });
}

test "issue 13778: a rejected nominal alternative's name is not related to a valid alternative's" {
    try expectTypeErrorTitles(
        \\Color := [Red(U64), Blue]
        \\
        \\g = |r| {
        \\    s = r.items
        \\    match s {
        \\        (Color.Green(x), _) | (_, x) => x
        \\        _ => 1.U64
        \\    }
        \\}
    , &.{"Invalid Nominal Tag"});
}

test "issue 13778: two valid alternatives that give one name conflicting types are reported" {
    try expectTypeErrorTitles(
        \\g = |r| {
        \\    s = r.items
        \\    match s {
        \\        (1.U8, x) | (x, {}) => 0.I64
        \\        _ => 1.I64
        \\    }
        \\}
    , &.{"Type Mismatch"});
}

test "issue 13778: a value matched by conflicting alternatives keeps its type for later uses" {
    try expectTypeErrorTitles(
        \\g = |r| {
        \\    s = r.items
        \\    v = match s {
        \\        (1.U8, x) | (x, {}) => 0.I64
        \\        _ => 1.I64
        \\    }
        \\    (v, Str.concat(s, ""))
        \\}
    , &.{ "Type Mismatch", "Type Mismatch" });
}
