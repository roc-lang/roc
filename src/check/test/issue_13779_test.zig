//! Regression tests for issue 13779.

const std = @import("std");
const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13779
//
// A string-literal pattern matched against a list of functions fails its
// `is_eq` requirement. The element's equality requirement is created while
// the branch body's frame drains the dispatch queue, and it belongs to the
// pattern's requirement, not to the body expression that ran the drain.

test "issue 13779: rejected is_eq of a string pattern beside a deferred numeral body" {
    const source =
        \\f = |l| match l {
        \\    [g, .. as rest] => {
        \\        _ = g("b")
        \\        match rest { "" => 2 }
        \\    }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorMsgs(&.{
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\        match rest { "" => 2 }
        \\```
        \\                     ^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    List(a -> _ret) where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        ++ "\n",
        \\**Type Does Not Support Equality**
        \\This expression is doing an equality check on a type that doesn't support equality.
        \\```roc
        \\        match rest { "" => 2 }
        \\```
        \\                     ^^
        \\
        \\The type is:
        \\
        \\    a -> _ret where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]
        \\
        \\Functions cannot be compared for equality.
        \\
        \\
        ++ "\n",
        \\**Non Exhaustive Match**
        \\This match expression doesn't cover all possible cases.
        \\```roc
        \\f = |l| match l {
        \\```
        \\        ^^^^^
        \\
        \\The value being matched on has type:
        \\        _List(a -> _ret) where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]_
        \\
        \\Missing patterns:
        \\        []
        \\
        \\Hint: Add branches to handle these cases, or use `_` to match anything.
        \\
        ++ "\n",
    });
}

test "issue 13779: rejected is_eq of a string pattern is reported at the pattern" {
    const source =
        \\f = |l| match l {
        \\    [g, .. as rest] => {
        \\        _ = g("b")
        \\        match rest { "" => ["a"] }
        \\    }
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorMsgs(&.{
        \\**Type Mismatch**
        \\This string literal is being used where a non-string type is needed.
        \\```roc
        \\        match rest { "" => ["a"] }
        \\```
        \\                     ^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    List(a -> _ret) where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]
        \\
        \\String literals can only have the type `Str`, or another type with a `from_quote` method.
        \\
        ++ "\n",
        \\**Type Does Not Support Equality**
        \\This expression is doing an equality check on a type that doesn't support equality.
        \\```roc
        \\        match rest { "" => ["a"] }
        \\```
        \\                     ^^
        \\
        \\The type is:
        \\
        \\    a -> _ret where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]
        \\
        \\Functions cannot be compared for equality.
        \\
        \\
        ++ "\n",
        \\**Non Exhaustive Match**
        \\This match expression doesn't cover all possible cases.
        \\```roc
        \\f = |l| match l {
        \\```
        \\        ^^^^^
        \\
        \\The value being matched on has type:
        \\        _List(a -> _ret) where [a.from_quote : Str -> Try(a, [BadQuotedBytes(Str)])]_
        \\
        \\Missing patterns:
        \\        []
        \\
        \\Hint: Add branches to handle these cases, or use `_` to match anything.
        \\
        ++ "\n",
    });
}
