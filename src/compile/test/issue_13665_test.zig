//! Regression test for https://github.com/roc-lang/roc/issues/13665.
//!
//! An unannotated function that returns `Err(Bad(...))` directly from one
//! branch and through `map_try(...)?` from the other must lower under Boxy:
//! both error tags belong to the function's one inferred error union.

const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\all = |xs| if xs.is_empty() Err(Bad("a")) else Ok(xs.map_try(|_| Err(Bad("b")))?)
    \\
    \\main! = |args| {
    \\    match all(args) {
    \\        Ok(_) => echo!("ok")
    \\        Err(Bad(s)) => echo!(s)
    \\    }
    \\    Ok({})
    \\}
;

test "issue 13665: an unannotated function returning one error tag from two places lowers" {
    inline for (.{ .boxy, .lss }) |strategy| {
        try harness.expectLowersToLirWithOptions(app_body, .{ .specialization_strategy = strategy });
    }
}
