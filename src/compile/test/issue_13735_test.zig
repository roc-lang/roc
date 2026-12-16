//! Regression tests for https://github.com/roc-lang/roc/issues/13735.
//!
//! A top-level destructure binds each of its names from one shared right-hand
//! side. When that right-hand side reads a polymorphic constant, every binder
//! is a constant of its own, with its own type, and each read of a binder at a
//! type lowers to the instance of the constant at that type. The program
//! checks and lowers under both specialization strategies.
const harness = @import("lower_to_lir_harness.zig");

const unannotated_pair =
    \\v = (B, 0)
    \\(x, y) = v
    \\
    \\main! = |_args| {
    \\    _ = x
    \\    _ = y
    \\    Ok({})
    \\}
;

const two_polymorphic_binders =
    \\v : ([B], [C])
    \\v = (B, C)
    \\(a, b) = v
    \\
    \\f1 : [A, B]
    \\f1 = a
    \\
    \\f2 : [B, C]
    \\f2 = b
    \\
    \\main! = |_args| {
    \\    match f1 {
    \\        A => echo!("A")
    \\        B => echo!("B")
    \\    }
    \\    match f2 {
    \\        B => echo!("B")
    \\        C => echo!("C")
    \\    }
    \\    Ok({})
    \\}
;

test "issue 13735: boxy lowers a top-level destructure of an unannotated polymorphic constant" {
    try harness.expectLowersToLirWithOptions(unannotated_pair, .{ .specialization_strategy = .boxy });
}

test "issue 13735: boxy lowers two polymorphic binders of a top-level destructure" {
    try harness.expectLowersToLirWithOptions(two_polymorphic_binders, .{ .specialization_strategy = .boxy });
}

test "issue 13735: lss lowers two polymorphic binders of a top-level destructure" {
    try harness.expectLowersToLirWithOptions(two_polymorphic_binders, .{ .specialization_strategy = .lss });
}

const one_binder_at_two_types =
    \\v : ({}, [B])
    \\v = ({}, B)
    \\(b, a) = v
    \\
    \\f1 : [A, B]
    \\f1 = a
    \\
    \\f2 : [B, C]
    \\f2 = a
    \\
    \\main! = |_args| {
    \\    _ = b
    \\    match f1 {
    \\        A => echo!("A")
    \\        B => echo!("B")
    \\    }
    \\    match f2 {
    \\        B => echo!("B")
    \\        C => echo!("C")
    \\    }
    \\    Ok({})
    \\}
;

const weak_destructure =
    \\empty : List(_a)
    \\empty = []
    \\
    \\id = |x| x
    \\
    \\(a, b) = id((empty, {}))
    \\
    \\main! = |_args| {
    \\    _ = a
    \\    _ = b
    \\    Ok({})
    \\}
;

const block_local_destructure =
    \\v = (B, 0)
    \\
    \\z = {
    \\    (x, y) = v
    \\    _ = x
    \\    y
    \\}
    \\
    \\main! = |_args| {
    \\    _ = z
    \\    Ok({})
    \\}
;

test "issue 13735: boxy lowers one binder of a top-level destructure read at two types" {
    try harness.expectLowersToLirWithOptions(one_binder_at_two_types, .{ .specialization_strategy = .boxy });
}

test "issue 13735: lss lowers one binder of a top-level destructure read at two types" {
    try harness.expectLowersToLirWithOptions(one_binder_at_two_types, .{ .specialization_strategy = .lss });
}

test "issue 13735: boxy lowers a weak top-level destructure" {
    try harness.expectLowersToLirWithOptions(weak_destructure, .{ .specialization_strategy = .boxy });
}

test "issue 13735: lss lowers a weak top-level destructure" {
    try harness.expectLowersToLirWithOptions(weak_destructure, .{ .specialization_strategy = .lss });
}

test "issue 13735: boxy lowers a block-local destructure of a polymorphic constant" {
    try harness.expectLowersToLirWithOptions(block_local_destructure, .{ .specialization_strategy = .boxy });
}

test "issue 13735: lss lowers a block-local destructure of a polymorphic constant" {
    try harness.expectLowersToLirWithOptions(block_local_destructure, .{ .specialization_strategy = .lss });
}

test "issue 13735: lss lowers a top-level destructure of an unannotated polymorphic constant" {
    try harness.expectLowersToLirWithOptions(unannotated_pair, .{ .specialization_strategy = .lss });
}
