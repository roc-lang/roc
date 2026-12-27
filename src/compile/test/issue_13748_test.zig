//! Regression for https://github.com/roc-lang/roc/issues/13748: a `Dict` whose
//! key and value are both `{}` has zero-sized entries, and LSS solved-LIR
//! lowering must lower it without reading fields out of a zero-sized local.

const harness = @import("lower_to_lir_harness.zig");

test "issue 13748: LSS lowers a Dict with zero-sized key and value" {
    try harness.expectLowersToLirWithOptions(
        \\x : Dict({}, {})
        \\x = Dict.single({}, {})
        \\
        \\main! = |_| Ok({})
    , .{ .specialization_strategy = .lss });
}

test "issue 13748: LSS lowers a Set of zero-sized elements" {
    try harness.expectLowersToLirWithOptions(
        \\x : Set({})
        \\x = Set.single({})
        \\
        \\main! = |_| Ok({})
    , .{ .specialization_strategy = .lss });
}

test "issue 13748: LSS lowers Set operations on zero-sized elements" {
    try harness.expectLowersToLirWithOptions(
        \\len = Set.len(Set.single({}))
        \\items = Set.to_list(Set.single({}))
        \\folded = Set.fold(Set.single({}), 0, |a, _| a)
        \\
        \\main! = |_| Ok({})
    , .{ .specialization_strategy = .lss });
}
