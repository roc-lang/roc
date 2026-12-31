//! Regression test for https://github.com/roc-lang/roc/issues/15305.
//!
//! `twice` and `thrice` each add `NearLimit` to the errors of the method they
//! call, and `walk` both calls itself and returns what `thrice` returns. The
//! error row that reaches `walk` holds `NearLimit` once, so the program checks
//! without a problem.

const TestEnv = @import("./TestEnv.zig");

test "issue 15305: a recursive method reaches two methods that add the same error" {
    var env = try TestEnv.init("Test",
        \\Walker := [Walker].{
        \\    step = |_, n| if n == 9.U64 Err(AtLimit) else Ok(n)
        \\    twice = |w, n| {
        \\        m = w.step(n)?
        \\        if m == 8 Err(NearLimit) else Ok(m)
        \\    }
        \\    thrice = |w, n| {
        \\        m = w.twice(n)?
        \\        if m == 7 Err(NearLimit) else Ok(m)
        \\    }
        \\    walk = |w, n| if n > 90 w.walk(n - 50) else w.thrice(n)
        \\}
        \\
        \\main = |n| Str.inspect(Walker.Walker.walk(n))
    );
    defer env.deinit();
    try env.assertNoErrors();
}
