//! Regression test for https://github.com/roc-lang/roc/issues/14168
//!
//! A format type that lacks a method a derived parser needs is a "Missing
//! Method" error, including when the parser is called with `?` on the
//! right-hand side of a record destructure. Checking reports the error and the
//! program still lowers.

const harness = @import("lower_to_lir_harness.zig");

/// `P` has no `parse_str`, which parsing a `Str` needs.
const source =
    \\P := {}.{}
    \\
    \\parse : Str -> Try(a, []) where [a.parser_for : P -> (Str -> Try({ value : a, rest : Str }, []))]
    \\parse = |str| {
    \\    T : a
    \\    parser = T.parser_for({})
    \\    { value, .. } = parser(str)?
    \\    Ok(value)
    \\}
    \\
    \\main! = |_args| {
    \\    r = parse("hi")
    \\    echo!("${Str.inspect(Ok("") == r)}\n")
    \\    Ok({})
    \\}
;

test "issue 14168: Monotype lowers a destructured parser call whose format lacks a method" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .lss,
        .allow_user_errors = true,
        .expected_report_title = "Missing Method",
    });
}

test "issue 14168: Boxy lowers a destructured parser call whose format lacks a method" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Missing Method",
    });
}
