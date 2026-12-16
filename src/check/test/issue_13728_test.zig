//! Regression coverage for https://github.com/roc-lang/roc/issues/13728.
//! An expression-position function generalizes only where its consumer
//! instantiates it. A lambda bound by a mutable `var` is consumed by the
//! binder's own type, which never generalizes, so the binder stays
//! monomorphic; an immutable binding of the same lambda still generalizes.
const TestEnv = @import("TestEnv.zig");

test "issue 13728 - var-bound lambda is not polymorphic" {
    const source =
        \\main = |_| {
        \\    var $f = |x| x
        \\    _a = $f("a")
        \\    _b = $f(1)
        \\    {}
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertTypeErrorTitles(&.{"Type Mismatch"});
}

test "issue 13728 - immutably bound lambda is polymorphic" {
    const source =
        \\main = |_| {
        \\    f = |x| x
        \\    _a = f("a")
        \\    _b = f(1)
        \\    {}
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();

    try env.assertNoErrors();
}
