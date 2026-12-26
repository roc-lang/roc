//! Regression tests for issue 14091.

const TestEnv = @import("./TestEnv.zig");

// repro for https://github.com/roc-lang/roc/issues/14091
//
// `T0` takes one type argument, so applying it to two is reported as a type
// application with too many arguments. Referencing an alias of that erroneous
// application from another alias reports nothing further, and checking runs to
// completion.

test "issue 14091: an alias of a wrong-arity application holding a tag union can be referenced by another alias" {
    const source =
        \\T0(a) := []
        \\T7 : T0(U8, [B])
        \\T19 : U8 -> T7
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}

test "issue 14091: an associated alias of a wrong-arity application holding a wildcard can be referenced by a sibling alias" {
    const source =
        \\T0(v1) := [].{
        \\    T7 : T0([A, ..v31], [B(_)])
        \\    T19(v37) : (v37, _v38), (v37, _) => T7
        \\}
    ;
    var test_env = try TestEnv.init("T0", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}

test "issue 14091: an alias whose record holds a rejected field type can be referenced by another alias" {
    const source =
        \\Bad : { ok : [A], bad : List(U8, [B]) }
        \\Use : U8 -> Bad
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}

test "issue 14091: a tag union passed to a parameter whose only use was rejected can be referenced through further aliases" {
    // `Mid` and `Wrapped` contain no error of their own. Each passes a tag
    // union to a parameter that only the rejected `List(a, a)` uses.
    const source =
        \\Bad(a) : List(a, a)
        \\Mid : Bad([B])
        \\Wrap(a) : { x : Bad(a) }
        \\Wrapped : Wrap([C])
        \\Use : { mid : Mid, wrapped : Wrapped }
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}

test "issue 14091: an alias rejected for its record row can be referenced by another alias" {
    const source =
        \\Ext(r) : { x : U8, ..r }
        \\Bad : Ext([B])
        \\Use : U8 -> Bad
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}

test "issue 14091: a rejected alias in a function body can be referenced by another alias there" {
    const source =
        \\f = |n| {
        \\    Bad : List(U8, [B])
        \\    Use : U8 -> Bad
        \\    g : Use
        \\    g = |x| [x]
        \\    g(n)
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Too Many Args");
}

test "issue 14091: a wrong-arity reference to a rejected alias is still reported" {
    const source =
        \\Bad(a) : List(a, [B])
        \\Use : { x : Bad(U8, U8) }
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&.{ "Too Many Args", "Too Many Args" });
}
