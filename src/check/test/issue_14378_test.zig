//! Repro for https://github.com/roc-lang/roc/issues/14378
//!
//! An associated binding of a type declared in a function body whose
//! right-hand side is a computed expression is a value of that body, and a
//! dispatch that selects it is rejected (design.md "Methods Never Capture").
//! The calls a derived encoder makes are dispatches like any other, so
//! checking reports one that selects such a binding.

const TestEnv = @import("./TestEnv.zig");

fn expectLocalValueMethod(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{"Method Is a Local Value"});
}

test "issue 14378: a derived encoder calling a format method computed in the enclosing function body is reported" {
    try expectLocalValueMethod(
        \\encode = |v| {
        \\    Fmt := [Fmt].{
        \\        encode_str = { f: |s, state| Ok(state + s.count_utf8_bytes()) }.f
        \\    }
        \\    Shape : Str
        \\    enc = Shape.encoder_for(Fmt.Fmt)
        \\    enc(v, 0.U64)
        \\}
    );
}

test "issue 14378: a derived encoder calling a field's encoder_for computed in the enclosing function body is reported" {
    try expectLocalValueMethod(
        \\go = |n| {
        \\    T := [A(U64)].{
        \\        encoder_for = { f: |_| |_, state| Ok(state) }.f
        \\    }
        \\    Json.to_str({ a: T.A(n) })
        \\}
    );
}

test "issue 14378: a derived parser calling a format method computed in the enclosing function body is reported" {
    try expectLocalValueMethod(
        \\parse = |v| {
        \\    Fmt := [Fmt].{
        \\        parse_str = { f: |_, state| Ok({ value: "x", rest: state }) }.f
        \\    }
        \\    Shape : Str
        \\    dec = Shape.parser_for(Fmt.Fmt)
        \\    dec(v)
        \\}
    );
}
