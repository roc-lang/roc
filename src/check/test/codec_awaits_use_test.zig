//! A derived codec whose value has a type the definition quantifies is a
//! requirement of the definition's scheme: each use chooses the type and
//! validates its own copy, so neither the definition's literal defaulting nor
//! the final codec validation may reject the definition first (design.md
//! "Parked Codec Relations Validate A Private Instance").
const TestEnv = @import("TestEnv.zig");

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertNoErrors();
}

// The program in https://github.com/roc-lang/roc/issues/14280#issuecomment-7969050473
test "encoding a record a later match closes leaves its other fields to each use" {
    try expectNoErrors(
        \\f = |x| {
        \\    json = Json.to_str(x)
        \\    match x {
        \\        { a: _, b: Red } => (1.U8, json)
        \\        { a: _, b: Blue } => (2, json)
        \\    }
        \\}
        \\
        \\num = f({ a: 1.U8, b: Red })
        \\str = f({ a: "one", b: Blue })
    );
}

test "encoding a tag union a later match closes leaves its payload to each use" {
    try expectNoErrors(
        \\f = |x| {
        \\    json = Json.to_str(x)
        \\    match x {
        \\        None => (json, [])
        \\        Some(n) => (json, [n])
        \\    }
        \\}
        \\
        \\num = f(Some(3.U8))
        \\str = f(Some("three"))
    );
}

test "encoding a tag built around a parameter leaves the payload to each use" {
    try expectNoErrors(
        \\reply = |data| Json.to_str(Success(data))
        \\
        \\num = reply(1.U8)
        \\str = reply("one")
    );
}

test "a tag payload nested in a list is left to each use" {
    try expectNoErrors(
        \\reply = |data| Json.to_str([Success(data)])
        \\
        \\num = reply(1.U8)
    );
}

test "a local helper encoding its argument and a captured value is left to each use" {
    try expectNoErrors(
        \\outer = |y| {
        \\    local = |data| Json.to_str(Both(data, y))
        \\    (local(1.U8), local("one"))
        \\}
        \\
        \\num = outer(2.U8)
        \\str = outer("two")
    );
}

test "a literal beside a parameter in an encoded record defaults without deciding the parameter" {
    try expectNoErrors(
        \\log_line = |text| Json.to_str({ level: "info", text })
        \\
        \\num = log_line(1.U8)
        \\str = log_line("started")
    );
}

test "a literal beside a parameter in an encoded tuple defaults without deciding the parameter" {
    try expectNoErrors(
        \\pair = |x| Json.to_str((x, 1))
        \\
        \\str = pair("one")
    );
}

test "a literal dictionary key defaults without deciding the encoded value" {
    try expectNoErrors(
        \\single = |x| Json.to_str(Dict.single("key", x))
        \\
        \\num = single(1.U8)
    );
}

test "a field a literal's method decides is encoded at that type" {
    try expectNoErrors(
        \\lengths = ["apple", "fig"].map(|word| { word, length: word.count_utf8_bytes() })
        \\
        \\json = Json.to_str(lengths)
        \\
        \\direct = |{}| Json.to_str({ length: "apple".count_utf8_bytes() })
    );
}

test "a use whose tag payload cannot be encoded is rejected at the use" {
    const source =
        \\reply = |data| Json.to_str(Success(data))
        \\
        \\bad = reply(|n| n + 1.U8)
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Missing Method", .{ .line = 3, .start_column = 7, .end_column = 32 });
}

test "a use whose record field cannot be encoded is rejected at the use" {
    const source =
        \\log_line = |text| Json.to_str({ level: "info", text })
        \\
        \\bad = log_line(|n| n + 1.U8)
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Missing Method", .{ .line = 3, .start_column = 7, .end_column = 32 });
}

test "an encoded part no use can decide is rejected" {
    var env = try TestEnv.init("Test",
        \\json = Json.to_str({ level: "info", items: [] })
    );
    defer env.deinit();
    try env.assertOneTypeProblemMsgContains("Missing Method", "part of that type never resolved to a concrete type");
}
