//! Regression test for https://github.com/roc-lang/roc/issues/14090: an
//! annotation that writes one type variable as both a tag union's and a
//! record's `..` is a Type Mismatch, reported once at the annotation, and
//! checking finishes when a `where` clause requires a method on that variable.
//! The other tests pin the same rules (design.md "Methods On Open Rows") for a
//! record rejected for another reason, and for a row variable that also occurs
//! as a type of its own.

const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "issue 14090: a where-constrained variable that is both a tag row and a record row is reported" {
    const source =
        \\f! : ([B, ..r], { ..r }) => {} where [r.m : r -> {}]
        \\f! = |_| {}
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .expected_report_count = 1, .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .expected_report_count = 1, .specialization_strategy = .boxy });
}

test "issue 14090: a variable that is both a tag row and a record row is reported once however often it is used" {
    const source =
        \\f : { ..r }, [B, ..r] -> {} where [r.m : r -> {}]
        \\f = |_, t| t.m()
        \\
        \\g = |a, b| f(a, b)
        \\
        \\h = f({ x: 1.U64 }, B)
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .expected_report_count = 1, .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .expected_report_count = 1, .specialization_strategy = .boxy });
}

test "issue 14090: a variable that is a record row and a where signature's tag row is reported once" {
    const source =
        \\f : { a : U64, ..r } -> {} where [r.m : r, [B, ..r] -> {}]
        \\f = |x| x.m(B)
        \\
        \\g = |y| f(y)
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .expected_report_count = 1, .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Type Mismatch", .expected_report_count = 1, .specialization_strategy = .boxy });
}

test "issue 14090: a requirement about a record rejected for a conflicting field is no evidence parameter" {
    const source =
        \\g = |x| {
        \\    { a, ..rest } = x
        \\    _ = a + 1.U64
        \\    _ = Str.is_empty(rest.a)
        \\    (x == x, rest)
        \\}
        \\
        \\main! = |_args| Ok({})
    ;
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Conflicting Field", .expected_report_count = 1, .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .allow_user_errors = true, .expected_report_title = "Conflicting Field", .expected_report_count = 1, .specialization_strategy = .boxy });
}

test "issue 14090: a requirement about a record holds where its row variable is first a type of its own" {
    const source =
        \\Foo := { a : U64, b : Str }.{
        \\    show : Foo -> Str
        \\    show = |foo| foo.b
        \\}
        \\
        \\T(v) : { a : U64, ..v }
        \\
        \\aliased : T(r) -> Str where [r.show : r -> Str]
        \\aliased = |x| x.show()
        \\
        \\rest_first : r, { a : U64, ..r } -> Str where [r.show : r -> Str]
        \\rest_first = |_, x| x.show()
        \\
        \\main! = |_args| {
        \\    foo : Foo
        \\    foo = { a: 1, b: "bee" }
        \\    _ = aliased(foo)
        \\    _ = rest_first({ b: "cat" }, foo)
        \\    Ok({})
        \\}
    ;
    try expectLowersToLirWithOptions(source, .{ .specialization_strategy = .lss });
    try expectLowersToLirWithOptions(source, .{ .specialization_strategy = .boxy });
}
