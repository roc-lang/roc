//! A top-level destructure is a top-level root: it is evaluated whether or not
//! its evaluation can reach code checking rejected, so each name it binds keeps
//! its root and a use of the name lowers. Found by `fuzz-canonicalize`.

const harness = @import("lower_to_lir_harness.zig");

test "top-level destructure of a rejected literal keeps its binder's root" {
    try harness.expectLowersToLirWithOptions(
        \\{ x } = 0
        \\
        \\q = x + 1
        \\
        \\main! = |_args| {
        \\    _ = q
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch" });
}

test "top-level destructure whose right-hand side reaches rejected code in one branch keeps its binder's root" {
    try harness.expectLowersToLirWithOptions(
        \\{ x } = if 1 > 2 { x: 1 } else { x: undefined_name }
        \\
        \\q = x + 1
        \\
        \\main! = |_args| {
        \\    _ = q
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Name Not In Scope" });
}
