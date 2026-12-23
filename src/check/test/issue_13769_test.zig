//! Regression test for issue 13769.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13769
//
// A top-level annotation separated from its definition by a malformed
// statement, whose body dispatches through a local alias of the annotation's
// rigid and has a value-less local annotation of that rigid, checks to
// completion: every static-dispatch scheme requirement candidate recorded while
// checking is captured by a generalization boundary.
test "issue 13769: dispatch on a local alias of a rigid after a malformed statement checks to completion" {
    const source =
        \\f : a
        \\)
        \\f = {
        \\    A : a
        \\    A.d
        \\    e : a
        \\    {}
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    _ = try test_env.typeProblemCount();
}
