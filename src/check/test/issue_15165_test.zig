//! Regression tests for https://github.com/roc-lang/roc/issues/15165.
//!
//! A `where` requirement on a row variable `r` holds for every record that ends
//! in `..r` in the annotation (design.md "Methods On Open Rows"), including a
//! record written only in the method type of another `where` requirement.

const TestEnv = @import("./TestEnv.zig");

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 15165: a row variable's method is callable on a record another requirement's method returns" {
    try expectNoErrors(
        \\Foo := { a : U64 }.{
        \\    show : Foo -> Str
        \\    show = |foo| "foo ${foo.a.to_str()}"
        \\}
        \\Holder := { foo : Foo }.{
        \\    get : Holder -> Foo
        \\    get = |h| h.foo
        \\}
        \\describe : a -> Str where [a.get : a -> { a : U64, ..r }, r.show : r -> Str]
        \\describe = |x| {
        \\    value = x.get()
        \\    if value.a == 1 value.show() else "other"
        \\}
        \\holder : Holder
        \\holder = { foo: { a: 1 } }
        \\described : Str
        \\described = describe(holder)
    );
}

test "issue 15165: a row variable's equality covers a record another requirement's method returns" {
    try expectNoErrors(
        \\f : a -> Bool where [a.get : a -> { a : U64, ..r }, r.is_eq : r, r -> Bool]
        \\f = |x| x.get() == x.get()
    );
}

test "issue 15165: a row variable's method is callable on an aliased record another requirement's method returns" {
    try expectNoErrors(
        \\T(v) : { a : U64, ..v }
        \\f : a -> Str where [a.get : a -> T(r), r.show : r -> Str]
        \\f = |x| x.get().show()
    );
}
