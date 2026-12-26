//! Chains of generated codec derivations (design.md "Codec Derivation
//! Recurrence"): a format method whose body or `where` clause requires a
//! generated codec makes the derivation that calls it require another. The
//! chain is accepted when it recurs or ends, and rejected otherwise.

const TestEnv = @import("TestEnv.zig");

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

fn expectRecursiveDispatches(source: []const u8, comptime count: usize) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertTypeErrorTitles(&@as([count][]const u8, @splat("Recursive Dispatch")));
}

test "codec derivation chain: parse_str that parses a Str at its own generic state recurs" {
    try expectNoErrors(
        \\Fmt := [Default, Done].{
        \\    parse_str : Fmt, s -> Try({ value : Str, rest : s }, [])
        \\    parse_str = |fmt, state| {
        \\        S : Str
        \\        match fmt {
        \\            Default => (S.parser_for(Fmt.Done))(state)
        \\            Done => Ok({ value: "done", rest: state })
        \\        }
        \\    }
        \\}
        \\
        \\expect Fmt.parse_str(Fmt.Default, {}) == Ok({ value: "done", rest: {} })
        \\
        \\main! = |_| Ok({})
    );
}

test "codec derivation chain: a format method that encodes at one closed state recurs" {
    try expectNoErrors(
        \\Fmt := [Default].{
        \\    encode_str : Str, s -> Try(s, [])
        \\    encode_str = |text, state| {
        \\        S : Str
        \\        if text == "" {
        \\            Ok(state)
        \\        } else {
        \\            _ = (S.encoder_for(Fmt.Default))("", [0.U8])
        \\            Ok(state)
        \\        }
        \\    }
        \\}
        \\
        \\expect Fmt.encode_str("a", {}) == Ok({})
        \\expect Fmt.encode_str("a", "x") == Ok("x")
        \\
        \\main! = |_| Ok({})
    );
}

test "codec derivation chain: a format method that encodes several ever larger fixed types ends" {
    try expectNoErrors(
        \\R1 : { a : Str }
        \\
        \\R2 : { a : R1 }
        \\
        \\R3 : { a : R2 }
        \\
        \\R4 : { a : R3 }
        \\
        \\encode : value, s -> Try(s, [])
        \\    where [value.encoder_for : Fmt -> (value, s -> Try(s, []))]
        \\encode = |value, state| {
        \\    Shape : value
        \\    (Shape.encoder_for(Fmt.Default))(value, state)
        \\}
        \\
        \\Fmt := [Default].{
        \\    rename_field : Fmt, Str -> Str
        \\    rename_field = |_, name| name
        \\
        \\    encode_record_start = |state, _| Ok({ container: {}, rest: state })
        \\
        \\    encode_record_field = |_, state, _| Ok({ container: {}, rest: state })
        \\
        \\    encode_record_end = |_, state| Ok(state)
        \\
        \\    encode_str : Str, s -> Try(s, [])
        \\    encode_str = |text, state| {
        \\        r1 : R1
        \\        r1 = { a: "" }
        \\        r2 : R2
        \\        r2 = { a: { a: "" } }
        \\        r3 : R3
        \\        r3 = { a: { a: { a: "" } } }
        \\        r4 : R4
        \\        r4 = { a: { a: { a: { a: "" } } } }
        \\        if text == "a" {
        \\            encode(r1, state)
        \\        } else if text == "b" {
        \\            encode(r2, state)
        \\        } else if text == "c" {
        \\            encode(r3, state)
        \\        } else if text == "d" {
        \\            encode(r4, state)
        \\        } else {
        \\            Ok(state)
        \\        }
        \\    }
        \\}
        \\
        \\expect Fmt.encode_str("d", {}) == Ok({})
        \\expect Fmt.encode_str("a", 1.U8) == Ok(1.U8)
        \\
        \\main! = |_| Ok({})
    );
}

test "codec derivation chain: a body-local format method that names the enclosing variable recurs at its own state" {
    try expectNoErrors(
        \\make : a, List(a) -> U64
        \\make = |x, xs| {
        \\    Fmt := [Default].{
        \\        encode_str : Str, s -> Try(s, [])
        \\        encode_str = |text, state| {
        \\            empty : List(a)
        \\            empty = []
        \\            S : Str
        \\            if text == "" {
        \\                Ok(state)
        \\            } else {
        \\                _ = List.len(empty)
        \\                (S.encoder_for(Fmt.Default))("", state)
        \\            }
        \\        }
        \\    }
        \\    S : Str
        \\    match (S.encoder_for(Fmt.Default))("a", [x]) {
        \\        Ok(out) => List.len(out) + List.len(xs)
        \\        Err(_) => 0
        \\    }
        \\}
        \\
        \\expect make(1.U8, [2.U8]) == 2
        \\expect make("a", ["b"]) == 2
        \\
        \\main! = |_| Ok({})
    );
}

test "codec derivation chain: parse_str that parses a Str at an ever larger state is rejected" {
    try expectRecursiveDispatches(
        \\Fmt := [Default].{
        \\    parse_str : Fmt, s -> Try({ value : Str, rest : s }, [])
        \\    parse_str = |fmt, state| {
        \\        S : Str
        \\        _ = (S.parser_for(fmt))([state])
        \\        Ok({ value: "", rest: state })
        \\    }
        \\}
        \\
        \\expect Fmt.parse_str(Fmt.Default, {}) == Ok({ value: "", rest: {} })
        \\
        \\main! = |_| Ok({})
    , 1);
}

test "codec derivation chain: format methods that encode through each other at an ever larger state are rejected" {
    try expectRecursiveDispatches(
        \\Fmt := [Default].{
        \\    encode_str : Str, s -> Try(s, [])
        \\    encode_str = |text, state| {
        \\        N : U64
        \\        _ = (N.encoder_for(Fmt.Default))(Str.count_utf8_bytes(text), (state, state))
        \\        Ok(state)
        \\    }
        \\
        \\    encode_u64 : U64, s -> Try(s, [])
        \\    encode_u64 = |_, state| {
        \\        S : Str
        \\        _ = (S.encoder_for(Fmt.Default))("", state)
        \\        Ok(state)
        \\    }
        \\}
        \\
        \\main! = |_| Ok({})
    , 2);
}
