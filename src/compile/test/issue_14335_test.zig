//! Regression tests for https://github.com/roc-lang/roc/issues/14335.
//!
//! An optional field's slot and the value it holds are at one checked codec
//! cursor. A derived parser records the field names of a record held there,
//! directly or inside another optional field or a tuple.
const harness = @import("lower_to_lir_harness.zig");

const nested_optional_records =
    \\Point := { x : I64, note? : { text : Str } }.{ parser_for : _ }
    \\
    \\Doc : {
    \\    a? : { n : I64 },
    \\    b? : { c? : { d? : I64 } },
    \\    e? : (I64, { s : Str }),
    \\    f? : Point,
    \\    g : List({ h? : { i : Bool } }),
    \\}
    \\
    \\parse : Str -> Try(Doc, _)
    \\parse = |s| Json.parse(s)
    \\
    \\main! = |_args| {
    \\    echo!(if parse("{}").is_ok() { "ok" } else { "err" })
    \\    Ok({})
    \\}
;

test "issue 14335: a parser reads records held by optional fields, specialized" {
    try harness.expectLowersToLirWithOptions(nested_optional_records, .{ .specialization_strategy = .lss });
}

test "issue 14335: a parser reads records held by optional fields, boxy" {
    try harness.expectLowersToLirWithOptions(nested_optional_records, .{ .specialization_strategy = .boxy });
}
