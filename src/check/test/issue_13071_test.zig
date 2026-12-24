//! Regression tests for https://github.com/roc-lang/roc/issues/13071.
//!
//! When a method call's `where` clause needs a method that a type does not
//! have, the missing-method error highlights that call. This holds whether the
//! receiver's nominal type is declared inside the block that names it or is
//! declared outside and named there through an alias.
const TestEnv = @import("TestEnv.zig");

/// The `txn.parse("x")` call on line 7 of `main_source`.
const parse_call: TestEnv.SourceSpan = .{ .line = 7, .start_column = 14, .end_column = 28 };

const main_source =
    \\import Lib
    \\
    \\main : {} -> Try({ a : Str }, [Bad])
    \\main = |_| {
    \\    txn = Lib.begin({})
    \\    result : Try({ a : Str }, [Bad])
    \\    result = txn.parse("x")
    \\    result
    \\}
;

test "issue 13071: missing method from a where clause highlights the call when the receiver's type is named through an alias" {
    var lib = try TestEnv.init("Lib",
        \\Lib :: [].{
        \\    Enc :: [Default].{}
        \\
        \\    Txn : LibTxn
        \\
        \\    begin : {} -> Txn
        \\    begin = |_| LibTxn.{ n: 0 }
        \\}
        \\
        \\LibTxn :: { n : U64 }.{
        \\    parse : Lib.Txn, Str -> Try(row, [Bad])
        \\        where [row.parser_for : Lib.Enc -> (Str -> Try({ value : row, rest : Str }, [Bad]))]
        \\    parse = |_, input| {
        \\        Row : row
        \\        Row.parser_for(Lib.Enc.Default)(input).map_ok(|parsed| parsed.value)
        \\    }
        \\}
    );
    defer lib.deinit();
    try lib.assertNoErrors();

    var main = try TestEnv.initWithImport("Main", main_source, "Lib", &lib);
    defer main.deinit();
    try main.assertOneTypeErrorHighlightsWithin("Missing Method", parse_call);
}

test "issue 13071: missing method from a where clause highlights the call when the receiver's type is nested" {
    var lib = try TestEnv.init("Lib",
        \\Lib :: [].{
        \\    Enc :: [Default].{}
        \\
        \\    Txn :: { n : U64 }.{
        \\        parse : Txn, Str -> Try(row, [Bad])
        \\            where [row.parser_for : Enc -> (Str -> Try({ value : row, rest : Str }, [Bad]))]
        \\        parse = |_, input| {
        \\            Row : row
        \\            Row.parser_for(Enc.Default)(input).map_ok(|parsed| parsed.value)
        \\        }
        \\    }
        \\
        \\    begin : {} -> Txn
        \\    begin = |_| Txn.{ n: 0 }
        \\}
    );
    defer lib.deinit();
    try lib.assertNoErrors();

    var main = try TestEnv.initWithImport("Main", main_source, "Lib", &lib);
    defer main.deinit();
    try main.assertOneTypeErrorHighlightsWithin("Missing Method", parse_call);
}

/// A library whose `Sink` is named through an alias, with a method that needs
/// a derived encoder and one that needs a derived parser. Its format has the
/// methods `format_methods` declares.
fn sinkLib(comptime format_methods: []const u8) []const u8 {
    return
    \\Lib :: [].{
    \\    Enc :: [Default].{
    ++ format_methods ++
        \\}
        \\
        \\    Sink : LibSink
        \\
        \\    open : {} -> Sink
        \\    open = |_| LibSink.{ n: 0 }
        \\}
        \\
        \\LibSink :: { n : U64 }.{
        \\    write : Lib.Sink, row -> Try(Str, [Bad])
        \\        where [row.encoder_for : Lib.Enc -> (row, Str -> Try(Str, [Bad]))]
        \\    write = |_, row| {
        \\        Row : row
        \\        Row.encoder_for(Lib.Enc.Default)(row, "")
        \\    }
        \\
        \\    read : Lib.Sink, Str -> Try(row, [Bad])
        \\        where [row.parser_for : Lib.Enc -> (Str -> Try({ value : row, rest : Str }, [Bad]))]
        \\    read = |_, input| {
        \\        Row : row
        \\        Row.parser_for(Lib.Enc.Default)(input).map_ok(|parsed| parsed.value)
        \\    }
        \\}
    ;
}

fn expectSinkUseHighlights(
    comptime format_methods: []const u8,
    main_source_text: []const u8,
    title: []const u8,
    call: TestEnv.SourceSpan,
) TestEnv.TestEnvError!void {
    var lib = try TestEnv.init("Lib", sinkLib(format_methods));
    defer lib.deinit();
    try lib.assertNoErrors();

    var main = try TestEnv.initWithImport("Main", main_source_text, "Lib", &lib);
    defer main.deinit();
    try main.assertOneTypeErrorHighlightsWithin(title, call);
}

const write_in_body =
    \\import Lib
    \\
    \\main : {} -> Try(Str, [Bad])
    \\main = |_| {
    \\    sink = Lib.open({})
    \\    sink.write({ a: "x" })
    \\}
;

const read_in_body =
    \\import Lib
    \\
    \\main : {} -> Try({ a : Str }, [Bad])
    \\main = |_| {
    \\    sink = Lib.open({})
    \\    sink.read("x")
    \\}
;

test "issue 13071: a method a derived encoder misses highlights the call that needs the encoder" {
    try expectSinkUseHighlights("", write_in_body, "Missing Method", .{ .line = 6, .start_column = 5, .end_column = 27 });
}

test "issue 13071: a method a derived encoder misses highlights the call in a top-level value" {
    try expectSinkUseHighlights("",
        \\import Lib
        \\
        \\sink = Lib.open({})
        \\
        \\result = sink.write({ a: "x" })
    , "Missing Method", .{ .line = 5, .start_column = 10, .end_column = 32 });
}

test "issue 13071: a parser format method of the wrong type highlights the call that needs the parser" {
    try expectSinkUseHighlights(
        \\
        \\        parse_record_start : Lib.Enc, U8 -> Try(U8, [Bad])
        \\        parse_record_start = |_, state| Ok(state)
        \\
    , read_in_body, "Type Mismatch", .{ .line = 6, .start_column = 5, .end_column = 19 });
}

test "issue 13071: an encoder format method of the wrong type highlights the call that needs the encoder" {
    try expectSinkUseHighlights(
        \\
        \\        encode_record_start : Str, U64, U64 -> Try({ container : {}, rest : Str }, [Bad])
        \\        encode_record_start = |state, _, _| Ok({ container: {}, rest: state })
        \\
    , write_in_body, "Type Mismatch", .{ .line = 6, .start_column = 5, .end_column = 27 });
}
