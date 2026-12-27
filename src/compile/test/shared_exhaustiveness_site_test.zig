//! An exhaustiveness site more than one compile-time root evaluates is
//! reported by the first root that reaches its missing case and matched,
//! without a second report, by each later one. Found by `fuzz-canonicalize`.

const harness = @import("lower_to_lir_harness.zig");

test "top-level destructure with two binders reports its missing case once" {
    // Each binder's extraction root matches the shared right-hand side
    // against the whole pattern.
    try harness.expectLowersToLirWithOptions(
        \\Element(a, c) = if 1 > 2 Element(1, 2) else E
        \\
        \\main! = |_args| {
        \\    _ = a
        \\    _ = c
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}

test "match in a two-binder destructure's right-hand side reports its missing case once" {
    try harness.expectLowersToLirWithOptions(
        \\Element(a, c) = match E {
        \\    Element(x, y) => Element(x, y)
        \\}
        \\
        \\main! = |_args| {
        \\    _ = a
        \\    _ = c
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Match", .expected_report_count = 1 });
}

test "match in a polymorphic constant read at two instances reports its missing case once" {
    // `root` is built with `Div`, which the `match` in `children` lacks.
    // `children` is evaluated at its canonical instance and at the instance
    // `count` reads, and both run the `match`.
    try harness.expectLowersToLirWithOptions(
        \\root = Div("div", [Text("hello")])
        \\
        \\children = match root {
        \\    Node(_tag, c) => c
        \\    Text(_) => []
        \\}
        \\
        \\count_child = |acc, child|
        \\    match child {
        \\        Text(_) => acc + 1
        \\        Node(_, _) => acc + 10
        \\    }
        \\
        \\count : I64
        \\count = List.fold(children, 0, count_child)
        \\
        \\main! = |_args| {
        \\    _ = count
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Match", .expected_report_count = 1 });
}

test "match in a function two compile-time roots call reports its missing case once" {
    // `first` and `second` each call `weight` with `C`, which its `match`
    // lacks. A function body is checked as runtime code, so checking reports
    // the `match` statically and each root's evaluation crashes at it
    // instead of deciding it empirically.
    try harness.expectLowersToLirWithOptions(
        \\weight : [A, B, C] -> U64
        \\weight = |tag|
        \\    match tag {
        \\        A => 1
        \\        B => 2
        \\    }
        \\
        \\first : U64
        \\first = weight(C)
        \\
        \\second : U64
        \\second = weight(C) + 1
        \\
        \\main! = |_args| {
        \\    _ = first
        \\    _ = second
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Match", .expected_report_count = 1 });
}

test "top-level destructure that binds nothing reports its missing case" {
    // No binder means no extraction root; a validation-only root matches
    // the right-hand side against the pattern instead.
    try harness.expectLowersToLirWithOptions(
        \\Element(_, _) = if 1 > 2 Element(1, 2) else E
        \\
        \\main! = |_args| Ok({})
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}

test "top-level destructure that binds nothing accepts a value it matches" {
    try harness.expectLowersToLir(
        \\Element(_, _) = if 2 > 1 Element(1, 2) else E
        \\
        \\main! = |_args| Ok({})
    );
}

test "destructure in a two-binder destructure's right-hand side reports its missing case once" {
    // Each of the outer binders' extraction roots evaluates the block that
    // holds the inner destructure, so it needs no validation root.
    try harness.expectLowersToLirWithOptions(
        \\main! = |_args| {
        \\    (a, b) = {
        \\        D() = B
        \\        (1.I64, 2.I64)
        \\    }
        \\    echo!(a.to_str())
        \\    echo!(b.to_str())
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}

test "destructure in the right-hand side of a destructure that binds nothing reports its missing case once" {
    // The outer destructure's validation root evaluates the inner one.
    try harness.expectLowersToLirWithOptions(
        \\main! = |_args| {
        \\    Ok(_) = {
        \\        D() = B
        \\        (0xFF.U32).to_u8_try()
        \\    }
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}

test "destructure in two nested two-binder destructures reports its missing case once" {
    try harness.expectLowersToLirWithOptions(
        \\main! = |_args| {
        \\    (a, b) = {
        \\        (c, d) = {
        \\            D() = B
        \\            (1.I64, 2.I64)
        \\        }
        \\        (d, c)
        \\    }
        \\    echo!(a.to_str())
        \\    echo!(b.to_str())
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}

test "destructure in extraction roots inside another root reports its missing case once" {
    // `[a, b]` is a root of its own, because the record beside it holds a
    // function, and it reads `a` and `b` from their extraction roots. The
    // root of `x` evaluates the same destructures.
    try harness.expectLowersToLirWithOptions(
        \\keep = |y| y
        \\
        \\main! = |_args| {
        \\    x = {
        \\        (a, b) = {
        \\            D() = B
        \\            (1.I64, 2.I64)
        \\        }
        \\        rec = { f: keep, v: [a, b] }
        \\        List.len(rec.v)
        \\    }
        \\    echo!(x.to_str())
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}

test "destructure in a branch a two-binder destructure's right-hand side never takes is accepted" {
    try harness.expectLowersToLir(
        \\main! = |_args| {
        \\    (a, b) = if 1.I64 > 2 {
        \\        D() = B
        \\        (1.I64, 2.I64)
        \\    } else (3, 4)
        \\    echo!(a.to_str())
        \\    echo!(b.to_str())
        \\    Ok({})
        \\}
    );
}

test "destructure in a lambda a root holds but never calls reports its missing case" {
    // The lambda's result is a function, so its body is no root, and no root
    // that holds the lambda evaluates the destructure.
    try harness.expectLowersToLirWithOptions(
        \\main! = |_args| {
        \\    x = {
        \\        _ = |_| {
        \\            D() = B
        \\            |y| y
        \\        }
        \\        5.I64
        \\    }
        \\    echo!(x.to_str())
        \\    Ok({})
        \\}
    , .{ .allow_user_errors = true, .expected_report_title = "Non Exhaustive Destructure", .expected_report_count = 1 });
}
