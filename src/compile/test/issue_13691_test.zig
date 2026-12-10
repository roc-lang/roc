//! Regression test for https://github.com/roc-lang/roc/issues/13691.
//!
//! A top-level value whose scrutinee is a match with an erroneous (infinitely
//! recursive) branch type still lowers: post-check lowering never instantiates
//! the erroneous checked type of that scrutinee.

const harness = @import("lower_to_lir_harness.zig");

test "issue 13691: matching on a match whose branch has an erroneous type lowers" {
    try harness.expectLowersToLirWithOptions(
        \\v = match match [] {
        \\        [a, .. as rest] => rest.append({ r1: a })
        \\    } {
        \\        _ => 0
        \\    }
        \\
        \\main! : {} => I32
        \\main! = |{}| 0
    , .{ .allow_user_errors = true });
}

test "issue 13691: a lambda whose parameter type is infinite lowers" {
    try harness.expectLowersToLirWithOptions(
        \\xs : List(Str)
        \\xs = List.map([], |v| {
        \\    _ = v(v)
        \\    "x"
        \\})
        \\
        \\main! : {} => I32
        \\main! = |{}| 0
    , .{ .allow_user_errors = true });
}
