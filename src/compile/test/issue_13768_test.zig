//! Regression tests for https://github.com/roc-lang/roc/issues/13768.
//!
//! A nested def whose annotation returns an undeclared type, with a body that
//! ends in a method dispatch on a captured value of the enclosing function,
//! reports the undeclared type and still lowers. The erroneous annotation
//! relates nothing to the nested body, so no dispatch requirement on the
//! captured value and no type in the enclosing function carries the error.

const harness = @import("lower_to_lir_harness.zig");

fn expectLowersWithUndeclaredType(comptime app_body: []const u8) harness.LowerToLirHarnessError!void {
    inline for (.{ .lss, .boxy }) |strategy| {
        try harness.expectLowersToLirWithOptions(app_body, .{
            .specialization_strategy = strategy,
            .allow_user_errors = true,
            .expected_report_title = "Undeclared Type",
        });
    }
}

test "issue 13768: returned nested def with an undeclared return type dispatching on a capture" {
    try expectLowersWithUndeclaredType(
        \\p = |f| {
        \\    w : I64 -> I
        \\    w = |_| f.e()
        \\    w
        \\}
        \\
        \\main! = |_args| {
        \\    _ = p
        \\    Ok({})
        \\}
    );
}

test "issue 13768: unreturned nested def with an undeclared return type dispatching on a capture" {
    try expectLowersWithUndeclaredType(
        \\make_map = |f| {
        \\    wrapped : I -> I
        \\    wrapped = |t| {
        \\        value : a
        \\        value = t
        \\        f(value).ee()
        \\    }
        \\}
        \\
        \\m = make_map(|x| x)
        \\
        \\main! = |_args| {
        \\    _ = m
        \\    Ok({})
        \\}
    );
}

test "issue 13768: called nested def with an undeclared return type dispatching on a capture" {
    try expectLowersWithUndeclaredType(
        \\p = |f| {
        \\    w : I64 -> I
        \\    w = |_| f.e()
        \\    w(1)
        \\}
        \\
        \\main! = |_args| {
        \\    _ = p
        \\    Ok({})
        \\}
    );
}
