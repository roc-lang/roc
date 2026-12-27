//! A binding whose annotated body is rejected keeps the type its annotation
//! declares. A block-local annotation can name an enclosing annotation's type
//! variable, directly or through a type declared over it, and that type then
//! names the enclosing variable itself.

const TestEnv = @import("TestEnv.zig");

fn expectTypeErrors(source: []const u8, titles: []const []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(titles);
}

test "rejected body: a rejected local value matches the enclosing variable it is annotated with" {
    try expectTypeErrors(
        \\outer : a, (a -> Str) -> Str
        \\outer = |x, show| {
        \\    inner : { v : a, s : Str }
        \\    inner = { v: x, s: 5.U8 }
        \\    show(inner.v)
        \\}
        \\
        \\main! = |_args| Ok({})
    , &.{"Type Mismatch"});
}

test "rejected body: a rejected local function takes only the enclosing variable it is annotated with" {
    try expectTypeErrors(
        \\outer : a -> Str
        \\outer = |x| {
        \\    inner : a, Str -> { v : a, s : Str }
        \\    inner = |y, _s| { v: y, s: 5.U8 }
        \\    _ok = inner(x, "")
        \\    inner("not an a", "").v
        \\}
        \\
        \\main! = |_args| Ok({})
    , &.{ "Type Mismatch", "Type Mismatch", "Type Mismatch" });
}

test "rejected body: a rejected local value of a type over the enclosing variable matches that type" {
    try expectTypeErrors(
        \\outer : a, (a -> Str) -> Str
        \\outer = |x, show| {
        \\    Wrap := [W(a)]
        \\    inner : { w : Wrap, s : Str }
        \\    inner = { w: Wrap.W(x), s: 5.U8 }
        \\    match inner.w {
        \\        Wrap.W(y) => show(y)
        \\    }
        \\}
        \\
        \\main! = |_args| Ok({})
    , &.{"Type Mismatch"});
}

test "rejected body: a rejected platform function takes only the abstract type it is annotated with" {
    try expectTypeErrors(
        \\platform ""
        \\    requires { [Model : model] for program : { init : model } }
        \\    exposes []
        \\    packages {}
        \\    provides { "roc_show": show_for_host }
        \\
        \\wrap : Model -> { v : Model, s : Str }
        \\wrap = |m| { v: m, s: 5.U8 }
        \\
        \\show_for_host : {} -> Str
        \\show_for_host = |_| {
        \\    _ok = wrap(program.init)
        \\    wrap("not a model").s
        \\}
    , &.{ "Type Mismatch", "Type Mismatch" });
}
