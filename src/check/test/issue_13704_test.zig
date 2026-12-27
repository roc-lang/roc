//! Regression test for issue 13704.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13704
//
// Matching a number pattern against a list of functions requires the list to
// support equality, which needs its functions to. Resolving the pattern's
// `is_eq` against `List` leaves the element's `is_eq` requirement behind; that
// requirement belongs to the pattern's equality, whose failure retires the
// `match`. It must not belong to the branch body the checker happens to be
// visiting when the requirement is resolved: retiring that body would replace
// its number literal, whose type is still waiting to be settled.
test "issue 13704: equality required by a literal pattern fails at the pattern, not the branch body" {
    const source =
        \\f = || match h { 1 => [1] }
        \\
        \\h : List(I32 -> I64)
        \\h = []
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertHasTypeError("Type Mismatch");

    var equality_failures: usize = 0;
    for (test_env.checker.problems.problems.items) |problem| {
        if (problem != .static_dispatch) continue;
        if (problem.static_dispatch != .type_does_not_support_equality) continue;
        const equality = problem.static_dispatch.type_does_not_support_equality;
        equality_failures += 1;
        const region = equality.owner_region orelse equality.fn_region;
        try std.testing.expectEqualStrings("1", source[region.start.offset..region.end.offset]);
        try std.testing.expectEqual(std.mem.find(u8, source, "1 =>").?, region.start.offset);
    }
    try std.testing.expectEqual(@as(usize, 1), equality_failures);
}

// A `for` loop's `iter` dispatch is a use its iterable makes: the requirement
// the selected `iter` leaves behind names the code in `iter` that needs it.
test "a requirement of a for loop's iter method reports the code that needs it" {
    const source =
        \\Bag(a) := [B(a)].{
        \\    iter : Bag(a) -> Iter(a) where [a.shout : a -> a]
        \\    iter = |B(x)| [x.shout()].iter()
        \\}
        \\
        \\joined = |_| {
        \\    var $s = ""
        \\    for x in Bag.B("s") {
        \\        $s = Str.concat($s, x)
        \\    }
        \\    $s
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertTypeErrorMsgs(&.{
        \\**Missing Method**
        \\A `where` clause requires the `shout` method here, but the type being used doesn't have that method.
        \\```roc
        \\    for x in Bag.B("s") {
        \\```
        \\             ^^^^^^^^^^
        \\
        \\The value's type, which does not have a method named `shout`, is:
        \\
        \\    Str
        \\
        \\**Hint:** For this to work, the type would need to have a method named `shout` associated with it in the type's declaration.
        \\
        \\This use needs that because of this code in the definition it uses:
        \\```roc
        \\    iter = |B(x)| [x.shout()].iter()
        \\```
        \\                   ^^^^^^^^^
        \\
        \\
        \\
    });
}
