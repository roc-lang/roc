//! Regression tests for https://github.com/roc-lang/roc/issues/13734
//!
//! A report about a top-level definition's infinite type points at the
//! definition's name, not at its whole body, so a long definition does not
//! fill the report. The type it shows is the one the program wrote: a number
//! literal's default type never appears in it.
const TestEnv = @import("TestEnv.zig");

test "issue 13734: infinite type report points at the definition's name" {
    var env = try TestEnv.init("Test",
        \\func = |a| func(
        \\    [a],
        \\)
    );
    defer env.deinit();
    try env.assertTypeErrorMsgs(&.{
        \\**Infinite Type**
        \\I am inferring a weird self-referential type.
        \\```roc
        \\func = |a| func(
        \\```
        \\^^^^
        \\
        \\Here is my best effort at writing down the type. You will see `<RecursiveType>` for parts of the type that repeat infinitely.
        \\
        \\    List(<RecursiveType>)
        \\
        \\
        \\
    });
}

test "issue 13734: infinite type report does not name a number literal's default type" {
    var env = try TestEnv.init("Test",
        \\get = |d, e| d.get(e)
        \\
        \\input = [404]
        \\
        \\main = input.map(|e| get(Dict.single(e, 1), (e, 2)))
    );
    defer env.deinit();
    try env.assertTypeErrorMsgs(&.{
        \\**Type Mismatch**
        \\This number is being used where a non-number type is needed.
        \\```roc
        \\input = [404]
        \\```
        \\         ^^^
        \\
        \\It gets that type from here:
        \\```roc
        \\main = input.map(|e| get(Dict.single(e, 1), (e, 2)))
        \\```
        \\                                            ^^^^^^
        \\
        \\Other code expects this to have the type:
        \\
        \\    (<RecursiveType>, c)
        \\      where [
        \\        c.from_numeral : Numeral -> Try(c, [InvalidNumeral(Str)]),
        \\        c.is_eq : c, c -> Bool,
        \\        c.to_hash : c, Hasher -> Hasher,
        \\      ]
        \\
        \\
        ,
        \\**Infinite Type**
        \\I am inferring a weird self-referential type.
        \\```roc
        \\input = [404]
        \\```
        \\^^^^^
        \\
        \\Here is my best effort at writing down the type. You will see `<RecursiveType>` for parts of the type that repeat infinitely.
        \\
        \\    (<RecursiveType>, c)
        \\      where [c.is_eq : c, c -> Bool
        \\         , c.to_hash : c, Hasher -> Hasher]
        \\
        \\
        \\
    });
}
