//! Regression tests for https://github.com/roc-lang/roc/issues/13721.
//!
//! A type error inside one `match` arm whose sibling arm gives the `match` a
//! valid type is reported by checking, and the program still lowers with
//! either specialization strategy: post-check lowering never reaches the
//! erroneous checked type from the failed arm.

const harness = @import("lower_to_lir_harness.zig");

const empty_list_infinite_type_source =
    \\f : I64 -> List(Str)
    \\f = |_| List.append(match [] {
    \\    [] => ["a"]
    \\    [p, ..] => p(p)
    \\}, "")
    \\
    \\main! = |_args| {
    \\    _ = f(1)
    \\    Ok({})
    \\}
;

const try_suffix_infinite_type_source =
    \\f = |_| match [] {
    \\    [] => True
    \\    [p, ..] => (True, [p, p?]).0
    \\}
    \\
    \\main! = |_args| {
    \\    _ = f(1)
    \\    Ok({})
    \\}
;

const live_field_access_error_source =
    \\Sh8 : [T5, T6(Bool, Str), T7(Bool, Str)]
    \\f = |_| {
    \\    v19 = 1
    \\    v20 : Sh8
    \\    v20 = T7(False, "")
    \\    match v20 {
    \\        T5 => (6, "")
    \\        T6(_, _) => (v19, "")
    \\        T7(_, p24) => ((v19).nofield, p24)
    \\    }
    \\}
    \\
    \\main! = |_args| {
    \\    _ = Str.inspect(f(T9))
    \\    Ok({})
    \\}
;

test "issue 13721: infinite type in a match arm over an empty list lowers with Boxy" {
    try harness.expectLowersToLirWithOptions(empty_list_infinite_type_source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Infinite Type",
    });
}

test "issue 13721: infinite type in a match arm over an empty list lowers with lambda-set specialization" {
    try harness.expectLowersToLirWithOptions(empty_list_infinite_type_source, .{
        .allow_user_errors = true,
        .expected_report_title = "Infinite Type",
    });
}

test "issue 13721: infinite type through a try suffix in a match arm over an empty list lowers with Boxy" {
    try harness.expectLowersToLirWithOptions(try_suffix_infinite_type_source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Infinite Type",
    });
}

test "issue 13721: infinite type through a try suffix in a match arm over an empty list lowers with lambda-set specialization" {
    try harness.expectLowersToLirWithOptions(try_suffix_infinite_type_source, .{
        .allow_user_errors = true,
        .expected_report_title = "Infinite Type",
    });
}

test "issue 13721: field access error in a match arm of a live function lowers with Boxy" {
    try harness.expectLowersToLirWithOptions(live_field_access_error_source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
    });
}

test "issue 13721: field access error in a match arm of a live function lowers with lambda-set specialization" {
    try harness.expectLowersToLirWithOptions(live_field_access_error_source, .{
        .allow_user_errors = true,
    });
}
