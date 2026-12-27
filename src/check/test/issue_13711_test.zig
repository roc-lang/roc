//! Regression test for issue 13711.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13711
//
// A where clause chaining two methods (`value.encode(Fmt)` produces a value
// whose own `out` method makes the result) checks cleanly when several calls
// pass fields of a record parameter's field, including two calls that pass
// the same field.
test "issue 13711: chained where-clause methods with two uses of the same nested field" {
    var env = try TestEnv.init("Show",
        \\Show := [].{
        \\    Shown := [Shown(Str)].{
        \\        out : Show.Shown -> Str
        \\        out = |Shown(s)| s
        \\    }
        \\
        \\    Fmt := [Fmt].{
        \\        encode_str : Show.Fmt, Str -> Try(Show.Shown, [])
        \\        encode_str = |_, s| Ok(Shown("<${s}>"))
        \\    }
        \\
        \\    show : a -> Str where [a.encode : a, Show.Fmt -> Try(given, []), given.out : given -> Str]
        \\    show = |value|
        \\        match value.encode(Fmt) {
        \\            Ok(given) => given.out()
        \\        }
        \\
        \\    view : { r : { a : Str, b : Str, c : Str } } -> Str
        \\    view = |{ r }| {
        \\        a = Show.show(r.a)
        \\        b = Show.show(r.b)
        \\        c1 = Show.show(r.c)
        \\        c2 = Show.show(r.c)
        \\        "${a} ${b} ${c1} ${c2}"
        \\    }
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}
