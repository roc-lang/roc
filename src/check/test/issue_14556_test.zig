//! Regression tests for https://github.com/roc-lang/roc/issues/14556: a derived
//! codec for a `Try(a, [Null])` or a nominal type waits for its type arguments
//! to be determined, so `a`'s requirement is inferred from the enclosing
//! function and an inferred record in a type argument closes first.

const TestEnv = @import("TestEnv.zig");

test "issue 14556: an unannotated function encodes a nullable type variable" {
    var env = try TestEnv.init("Test",
        \\cell : Try(a, [Null]) -> Str where [a.Json.Encodable([])]
        \\cell = |value| Json.to_str(value)
        \\
        \\row = |name, age| "${name}: ${cell(age)}"
        \\
        \\used = row("Ann", Ok(30.U64))
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("used", "Str");
}

test "issue 14556: a returned record literal is encoded inside a nominal type" {
    var env = try TestEnv.init("Test",
        \\Page(a) := { items : List(a) }.{
        \\    encoder_for : _
        \\}
        \\
        \\new_order = |id| {
        \\    order = { id: id }
        \\    { order: order, json: Json.to_str(Page.{ items: [order] }) }
        \\}
        \\
        \\used = new_order(7.U64).json
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("used", "Str");
}

test "issue 14556: a record used through field access is parsed inside a nominal type" {
    var env = try TestEnv.init("Test",
        \\Page(a) := { items : List(a) }.{
        \\    parser_for : _
        \\}
        \\
        \\names = |json|
        \\    match Json.parse(json) {
        \\        Ok(Page.{ items }) => List.map(items, |person| Str.concat(person.name, "!"))
        \\        Err(_) => []
        \\    }
        \\
        \\used = names("{\"items\":[{\"name\":\"Ann\"}]}")
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("used", "List(Str)");
}
