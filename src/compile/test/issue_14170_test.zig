//! Repro for https://github.com/roc-lang/roc/issues/14170
//!
//! An `expect!` or effectful `expect` inside a function body is a compile-time
//! error, including when the last line of its condition can be evaluated at
//! compile time. The compiler reports the error and still lowers the rejected
//! program to LIR under both lowering strategies.

const base = @import("base");
const expectLowersToLirWithOptions = @import("lower_to_lir_harness.zig").expectLowersToLirWithOptions;

test "issue 14170: expect! in a function body with a compile-time last line is reported" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try expectLowersToLirWithOptions(
            \\main! = |_args| {
            \\    expect! {
            \\        echo!("hi")
            \\        1 + 1 == 2
            \\    }
            \\    Ok({})
            \\}
        , .{
            .allow_user_errors = true,
            .expected_report_title = "Effectful Expect Not At Top Level",
            .specialization_strategy = strategy,
        });
    }
}

test "issue 14170: effectful expect in a function body with a compile-time last line is reported" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try expectLowersToLirWithOptions(
            \\main! = |_args| {
            \\    expect {
            \\        echo!("hi")
            \\        1 + 1 == 2
            \\    }
            \\    Ok({})
            \\}
        , .{
            .allow_user_errors = true,
            .expected_report_title = "Effectful Expect",
            .specialization_strategy = strategy,
        });
    }
}

test "issue 14170: a local function in an effectful expect is not promoted" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try expectLowersToLirWithOptions(
            \\main! = |_args| {
            \\    expect {
            \\        echo!("hi")
            \\        double = |n| n * 2
            \\        double(3) == 6
            \\    }
            \\    Ok({})
            \\}
        , .{
            .allow_user_errors = true,
            .expected_report_title = "Effectful Expect",
            .expected_report_count = 1,
            .specialization_strategy = strategy,
        });
    }
}

test "issue 14170: an expect that is effectful through a method is reported" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try expectLowersToLirWithOptions(
            \\Thing := { n : U64 }.{
            \\    go! : Thing => Bool
            \\    go! = |t| {
            \\        echo!("hi")
            \\        t.n == 1
            \\    }
            \\}
            \\
            \\main! = |_args| {
            \\    expect {
            \\        t : Thing
            \\        t = { n: 1 }
            \\        a = t.go!()
            \\        (1 + 1 == 2) and a
            \\    }
            \\    Ok({})
            \\}
        , .{
            .allow_user_errors = true,
            .expected_report_title = "Effectful Expect",
            .expected_report_count = 1,
            .specialization_strategy = strategy,
        });
    }
}

test "issue 14170: a local function in a value cycle found through a method is not promoted" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try expectLowersToLirWithOptions(
            \\Thing := { n : U64 }.{
            \\    get : Thing -> U64
            \\    get = |t| t.n + start
            \\}
            \\
            \\start : U64
            \\start = {
            \\    double = |n| n * 2
            \\    t : Thing
            \\    t = { n: 1 }
            \\    double(3) + t.get()
            \\}
            \\
            \\main! = |_args| {
            \\    echo!(start.to_str())
            \\    Ok({})
            \\}
        , .{
            .allow_user_errors = true,
            .expected_report_title = "Circular Value Definition",
            .expected_report_count = 1,
            .specialization_strategy = strategy,
        });
    }
}

test "issue 14170: expect! that runs effects in a function body gets only the top-level error" {
    for ([_]base.SpecializationStrategy{ .lss, .boxy }) |strategy| {
        try expectLowersToLirWithOptions(
            \\main! = |_args| {
            \\    expect! {
            \\        echo!("hi")
            \\        1 + 1 == 2
            \\    }
            \\    Ok({})
            \\}
        , .{
            .allow_user_errors = true,
            .expected_report_title = "Effectful Expect Not At Top Level",
            .expected_report_count = 1,
            .specialization_strategy = strategy,
        });
    }
}
