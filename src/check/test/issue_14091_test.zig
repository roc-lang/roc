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
