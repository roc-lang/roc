//! Regression tests for https://github.com/roc-lang/roc/issues/14171: using an
//! associated item that has an annotation but no implementation is reported at
//! the use when the item's type is declared inside a function, as it is when
//! the type is declared at the top level.

const TestEnv = @import("./TestEnv.zig");

test "issue 14171: referencing a local type's associated value with no implementation is reported" {
    const source =
        \\render_label = |_| {
        \\    Label := {}.{
        \\        render : Str
        \\    }
        \\    Label.render
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertHasTypeError("Reference Has No Value");
}

test "issue 14171: calling a local type's associated function with no implementation is reported" {
    const source =
        \\render_label = |_| {
        \\    Label := {}.{
        \\        render : Str -> Str
        \\    }
        \\    Label.render("x")
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertHasTypeError("Reference Has No Value");
}

test "issue 14171: a compile-time use of a local type's associated value with no implementation is reported" {
    const source =
        \\make_label = |value| {
        \\    Label := {}.{
        \\        render : a
        \\    }
        \\    Label.render
        \\}
        \\
        \\label = make_label(42.I64)
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertHasTypeError("Reference Has No Value");
}
