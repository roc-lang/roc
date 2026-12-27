//! An optional field's kind already says the field can be left out, so its
//! type is an ordinary value's: the record-field-only `Try(ok, [Missing])`
//! form has no meaning there, and a derived codec over it is rejected as one
//! over `List(Try(ok, [Missing]))` is. Any other `Try` is an ordinary value.

const TestEnv = @import("TestEnv.zig");

test "derived parser rejects an optional field whose type is the missing-field form" {
    var test_env = try TestEnv.init("Test",
        \\parsed : Try({ a ?: Try(U64, [Missing]) }, _)
        \\parsed = Json.parse("{\"a\":1}")
    );
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Missing Method", "does not have a method named `parser_for`");
}

test "derived encoder rejects an optional field whose type is the missing-field form" {
    var test_env = try TestEnv.init("Test",
        \\value : { a ?: Try(U64, [Missing]) }
        \\value = { a: Ok(1) }
        \\
        \\out = Json.to_str(value)
    );
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Missing Method", "does not have a method named `encoder_for`");
}

test "derived codecs reject a nested optional field whose type is the missing-field form" {
    var test_env = try TestEnv.init("Test",
        \\parsed : Try({ outer : List({ a ?: Try(U64, [Missing]) }) }, _)
        \\parsed = Json.parse("{\"outer\":[]}")
        \\
        \\value : { outer ?: { a ?: Try(U64, [Missing]) } }
        \\value = { outer: { a: Ok(1) } }
        \\
        \\out = Json.to_str(value)
    );
    defer test_env.deinit();

    try test_env.assertTypeErrorTitles(&.{ "Missing Method", "Missing Method" });
}

test "derived parser rejects an optional field whose error argument is never determined" {
    var test_env = try TestEnv.init("Test",
        \\parsed : Try({ a ?: Try(U64, _) }, _)
        \\parsed = Json.parse("{\"a\":1}")
    );
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Missing Method", "never resolved to a concrete type");
}

test "derived codecs accept an optional field of any other Try" {
    var test_env = try TestEnv.init("Test",
        \\Fields : { a ?: Try(U64, [Null]), b ?: Try(U64, [Bad(Str)]), c : Try(U64, [Missing]) }
        \\
        \\parsed : Try(Fields, _)
        \\parsed = Json.parse("{}")
        \\
        \\value : Fields
        \\value = { a: Err(Null), b: Ok(1), c: Err(Missing) }
        \\
        \\out = Json.to_str(value)
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}

test "an optional field of the missing-field form is an ordinary field outside a codec" {
    var test_env = try TestEnv.init("Test",
        \\value : { a ?: Try(U64, [Missing]) }
        \\value = { a: Err(Missing) }
        \\
        \\read = value.?a
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
}
