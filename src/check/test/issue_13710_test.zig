//! repro for https://github.com/roc-lang/roc/issues/13710
//! A number literal that a local closure passes to a captured function stays
//! polymorphic: `v` accepts a function over any number type, so callers at
//! `U8` and at `U16` both check cleanly.

const TestEnv = @import("TestEnv.zig");

test "issue 13710: literal passed to a captured function inside a local closure stays polymorphic" {
    var env = try TestEnv.init("Shared",
        \\Shared := [].{
        \\    v = |f| {
        \\        k = || f(1)
        \\        k()
        \\    }
        \\
        \\    small : (U8 -> Str) -> Str
        \\    small = |g| v(g)
        \\
        \\    large : (U16 -> Str) -> Str
        \\    large = |g| v(g)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 13710: literal passed to a captured function from a nested local closure stays polymorphic" {
    var env = try TestEnv.init("Shared",
        \\Shared := [].{
        \\    v = |f| {
        \\        k = || {
        \\            j = || f(1)
        \\            j()
        \\        }
        \\        k()
        \\    }
        \\
        \\    small : (U8 -> Str) -> Str
        \\    small = |g| v(g)
        \\
        \\    large : (U16 -> Str) -> Str
        \\    large = |g| v(g)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}
