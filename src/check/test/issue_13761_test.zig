//! Regression tests for issues 13761 and 13763.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13761
//
// A builtin number type takes no type arguments, so applying one to an
// argument, as in `I64(U8)`, is reported as a type application with too many
// arguments, the same way `Str(U8)` is.

test "issue 13761: a builtin number type applied to an argument in a value annotation reports too many args" {
    const source =
        \\x : I64(U8)
        \\x = 1
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}

test "issue 13761: a builtin number type applied to an argument in a nominal declaration reports too many args" {
    const source =
        \\Foo := [Val(I64(U8))]
    ;
    var test_env = try TestEnv.init("Foo", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}

// https://github.com/roc-lang/roc/issues/13763
//
// A platform's `requires` for-clause alias, like `Model` in
// `[Model : m] for main : U8`, takes no type arguments either.

test "issue 13763: a requires for-clause alias applied to an argument in a value annotation reports too many args" {
    const source =
        \\platform ""
        \\    requires { [Model : m] for main : U8 }
        \\    exposes []
        \\    packages {}
        \\    provides {}
        \\
        \\X : Model(U8)
    ;
    var test_env = try TestEnv.init("Platform", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}

test "issue 13763: a requires for-clause alias applied to an argument in a nominal declaration reports too many args" {
    const source =
        \\platform ""
        \\    requires { [Model : m] for main : U8 }
        \\    exposes []
        \\    packages {}
        \\    provides {}
        \\
        \\X := [A(Model(U8))]
    ;
    var test_env = try TestEnv.init("Platform", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}
