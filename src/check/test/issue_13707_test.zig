//! repro for https://github.com/roc-lang/roc/issues/13707
//! A function whose closure is checked against an effectful function type
//! still generalizes: `show` is generic in `f` and `n`, so callers at `U8`
//! and at `U16` both check cleanly.

const TestEnv = @import("TestEnv.zig");

test "issue 13707: closure checked against an effectful item type keeps its enclosing function generic" {
    var env = try TestEnv.init("Shared",
        \\Shared := [].{
        \\    keep : List(() => Str) -> Str
        \\    keep = |_| "kept"
        \\
        \\    show = |f, n| keep([|| f(n)])
        \\
        \\    small : (U8 -> Str), U8 -> Str
        \\    small = |g, x| show(g, x)
        \\
        \\    large : (U16 -> Str), U16 -> Str
        \\    large = |g, x| show(g, x)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 13707: closure checked against a pure item type keeps its enclosing function generic" {
    var env = try TestEnv.init("Shared",
        \\Shared := [].{
        \\    keep : List(() -> Str) -> Str
        \\    keep = |_| "kept"
        \\
        \\    show = |f, n| keep([|| f(n)])
        \\
        \\    small : (U8 -> Str), U8 -> Str
        \\    small = |g, x| show(g, x)
        \\
        \\    large : (U16 -> Str), U16 -> Str
        \\    large = |g, x| show(g, x)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 13707: closure in a record field checked against an effectful type keeps its enclosing function generic" {
    var env = try TestEnv.init("Shared",
        \\Shared := [].{
        \\    keep : { run : () => Str } -> Str
        \\    keep = |_| "kept"
        \\
        \\    show = |f, n| keep({ run: || f(n) })
        \\
        \\    small : (U8 -> Str), U8 -> Str
        \\    small = |g, x| show(g, x)
        \\
        \\    large : (U16 => Str), U16 -> Str
        \\    large = |g, x| show(g, x)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}
