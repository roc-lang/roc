//! Regression test for https://github.com/roc-lang/roc/issues/14335.
//!
//! `Json.parse` into a record with an optional field that holds a record
//! lowers to LIR when the program is specialized.

const harness = @import("lower_to_lir_harness.zig");

test "issue 14335: Json.parse into an optional field holding a record specializes" {
    try harness.expectLowersToLirWithOptions(
        \\parse : Str -> Try({ a? : { n : I64 } }, _)
        \\parse = |s| Json.parse(s)
        \\
        \\main! = |_args| {
        \\    echo!(Str.inspect(parse("{\"a\":{\"n\":1}}")))
        \\    Ok({})
        \\}
    , .{ .specialization_strategy = .lss });
}
