//! Regression tests for https://github.com/roc-lang/roc/issues/13477.
//!
//! A custom `parser_for` on a nominal type satisfies `Json.parse` for a record
//! containing that type regardless of whether the nominal type is declared
//! before or after the definition that parses it.
const TestEnv = @import("TestEnv.zig");

const member_decl =
    \\Member := [Text(Str), NotText].{
    \\    parser_for = |encoding| |state|
    \\        match Json.parse_str(encoding, state) {
    \\            Ok(parsed) => Ok({ value: Text(parsed.value), rest: parsed.rest })
    \\            Err(_) => {
    \\                rest = Json.skip_json_value(encoding, state)?
    \\                Ok({ value: NotText, rest })
    \\            }
    \\        }
    \\}
;

const parse_decl =
    \\parse : Str -> Try({ member : Member }, [Corrupt])
    \\parse = |text| Json.parse(text).map_err(|_| Corrupt)
;

test "issue 13477: custom parser_for checks cleanly when the nominal type is declared after its use" {
    var env = try TestEnv.init("Repro", "Repro :: [].{}\n\n" ++ parse_decl ++ "\n\n" ++ member_decl ++
        "\n\nexpect parse(\"{\\\"member\\\":\\\"x\\\"}\").is_ok()\n");
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 13477: custom parser_for checks cleanly when the nominal type is declared before its use" {
    var env = try TestEnv.init("Repro", "Repro :: [].{}\n\n" ++ member_decl ++ "\n\n" ++ parse_decl ++
        "\n\nexpect parse(\"{\\\"member\\\":\\\"x\\\"}\").is_ok()\n");
    defer env.deinit();
    try env.assertNoErrors();
}
