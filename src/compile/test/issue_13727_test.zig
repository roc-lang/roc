//! Regression tests for https://github.com/roc-lang/roc/issues/13727: a
//! refutable destructuring let-binding (`Try.Ok(v) = ...`) inside a function,
//! whose right-hand side calls a `where`-constrained polymorphic function,
//! checks cleanly and lowers to LIR under both lowering strategies.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

const source =
    \\mk : List(a) -> Try(List(a), [Bad]) where [a.to_str : a -> Str]
    \\mk = |xs| {
    \\    _ = List.map(xs, |x| x.to_str())
    \\    Ok(xs)
    \\}
    \\
    \\f = |_x| {
    \\    Try.Ok(v) = mk([])
    \\    v
    \\}
    \\
    \\main! = |_args| Ok({})
;

test "issue 13727: refutable destructuring of a where-constrained call inside a function lowers under boxy" {
    try expectLowersToLirWithOptions(source, .{ .specialization_strategy = .boxy });
}

test "issue 13727: refutable destructuring of a where-constrained call inside a function lowers under lss" {
    try expectLowersToLirWithOptions(source, .{ .specialization_strategy = .lss });
}

const annotated_source =
    \\mk : List(a) -> Try(List(a), [Bad]) where [a.to_str : a -> Str]
    \\mk = |xs| {
    \\    _ = List.map(xs, |x| x.to_str())
    \\    Ok(xs)
    \\}
    \\
    \\f : U64 -> List(a) where [a.to_str : a -> Str]
    \\f = |_x| {
    \\    Try.Ok(v) = mk([])
    \\    v
    \\}
    \\
    \\main! = |_args| Ok({})
;

test "issue 13727: refutable destructuring of a where-constrained call inside an annotated function lowers under boxy" {
    try expectLowersToLirWithOptions(annotated_source, .{ .specialization_strategy = .boxy });
}

test "issue 13727: refutable destructuring of a where-constrained call inside an annotated function lowers under lss" {
    try expectLowersToLirWithOptions(annotated_source, .{ .specialization_strategy = .lss });
}

const numeral_source =
    \\f = |_x| {
    \\    Ok(v) = List.get([1], 0)
    \\    v
    \\}
    \\
    \\main! = |_args| Ok({})
;

test "issue 13727: refutable destructuring of a polymorphic numeral inside a function lowers under boxy" {
    try expectLowersToLirWithOptions(numeral_source, .{ .specialization_strategy = .boxy });
}

test "issue 13727: refutable destructuring of a polymorphic numeral inside a function lowers under lss" {
    try expectLowersToLirWithOptions(numeral_source, .{ .specialization_strategy = .lss });
}

const nested_source =
    \\mk : List(a) -> Try(List(a), [Bad]) where [a.to_str : a -> Str]
    \\mk = |xs| {
    \\    _ = List.map(xs, |x| x.to_str())
    \\    Ok(xs)
    \\}
    \\
    \\f = |_x| {
    \\    g = |_y| {
    \\        Try.Ok(v) = mk([])
    \\        v
    \\    }
    \\    g(1)
    \\}
    \\
    \\main! = |_args| Ok({})
;

test "issue 13727: refutable destructuring of a where-constrained call inside a nested function lowers under boxy" {
    try expectLowersToLirWithOptions(nested_source, .{ .specialization_strategy = .boxy });
}

test "issue 13727: refutable destructuring of a where-constrained call inside a nested function lowers under lss" {
    try expectLowersToLirWithOptions(nested_source, .{ .specialization_strategy = .lss });
}
