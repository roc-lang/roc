//! Repro for https://github.com/roc-lang/roc/issues/14378
//!
//! A derived encoder can reach a method that checking rejected. Checking
//! reports the rejected method, and the program still lowers under both
//! specialization strategies, so a build shows the report.

const harness = @import("lower_to_lir_harness.zig");

/// `T`'s `encoder_for` is not a function, so the encoder derived for the
/// record holding a `T` calls a rejected method.
const source =
    \\T := [A].{
    \\    encoder_for = 5
    \\}
    \\
    \\unused = |_| Json.to_str({ a: T.A })
    \\
    \\main! = |_args| {
    \\    echo!("hi")
    \\    Ok({})
    \\}
;

test "issue 14378: Boxy lowers a derived encoder that calls a rejected method" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}

test "issue 14378: Monotype lowers a derived encoder that calls a rejected method" {
    try harness.expectLowersToLirWithOptions(source, .{
        .specialization_strategy = .lss,
        .allow_user_errors = true,
        .expected_report_title = "Type Mismatch",
    });
}

/// Each `T`'s codec method captures `n`, which checking reports once the
/// codecs calling it are derived. `wrap` derives its codec from its type
/// variable's own evidence, so its rejected call is a forwarded one.
const capturing_source =
    \\wrap = |items| Json.to_str({ a: items })
    \\
    \\encode = |n| {
    \\    T := [A(U64)].{
    \\        encoder_for = |fmt| {
    \\            enc = Str.encoder_for(fmt)
    \\            |_, state| enc(Str.inspect(n), state)
    \\        }
    \\    }
    \\    (Json.to_str({ a: T.A(n) }), wrap([T.A(n)]))
    \\}
    \\
    \\parse = |n| {
    \\    Fmt := [Fmt].{
    \\        parse_str = |_, state| Ok({ value: Str.inspect(n), rest: state })
    \\    }
    \\    Shape : Str
    \\    dec = Shape.parser_for(Fmt.Fmt)
    \\    dec(n)
    \\}
    \\
    \\main! = |args| {
    \\    n = args.len()
    \\    echo!(Str.inspect(encode(n)))
    \\    echo!(Str.inspect(parse(n)))
    \\    Ok({})
    \\}
;

test "issue 14378: Boxy lowers derived codecs that call methods rejected after derivation" {
    try harness.expectLowersToLirWithOptions(capturing_source, .{
        .specialization_strategy = .boxy,
        .allow_user_errors = true,
        .expected_report_title = "Method Captures a Local Value",
    });
}

test "issue 14378: Monotype lowers derived codecs that call methods rejected after derivation" {
    try harness.expectLowersToLirWithOptions(capturing_source, .{
        .specialization_strategy = .lss,
        .allow_user_errors = true,
        .expected_report_title = "Method Captures a Local Value",
    });
}
