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

test "issue 13477: a custom parser_for reached through a list checks cleanly when declared after its use" {
    var env = try TestEnv.init("Repro", "Repro :: [].{}\n\n" ++
        \\parse : Str -> Try(List(Member), [Corrupt])
        \\parse = |text| Json.parse(text).map_err(|_| Corrupt)
        \\
        \\
    ++ member_decl ++ "\n");
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 13477: a custom parser_for reached through a generated parser checks cleanly when declared after its use" {
    var env = try TestEnv.init("Repro", "Repro :: [].{}\n\n" ++
        \\parse : Str -> Try(Wrapper, [Corrupt])
        \\parse = |text| Json.parse(text).map_err(|_| Corrupt)
        \\
        \\Wrapper := { member : Member }.{
        \\    parser_for : _
        \\}
        \\
        \\
    ++ member_decl ++ "\n");
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 13477: a custom encoder_for checks cleanly when the nominal type is declared after its use" {
    var env = try TestEnv.init("Repro",
        \\Repro :: [].{}
        \\
        \\render : Member -> Str
        \\render = |member| Json.to_str({ member })
        \\
        \\Member := [Text(Str), NotText].{
        \\    encoder_for = |encoding| |member, state|
        \\        match member {
        \\            Text(text) => Str.encoder_for(encoding)(text, state)
        \\            NotText => Str.encoder_for(encoding)("", state)
        \\        }
        \\}
        \\
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 13477: a generic parse helper used before the custom parser_for it reaches checks cleanly" {
    var env = try TestEnv.init("Repro", "Repro :: [].{}\n\n" ++
        \\parse_any = |text| Json.parse(text).map_err(|_| Corrupt)
        \\
        \\parse : Str -> Try({ member : Member }, [Corrupt])
        \\parse = |text| parse_any(text)
        \\
        \\
    ++ member_decl ++ "\n");
    defer env.deinit();
    try env.assertNoErrors();
}
