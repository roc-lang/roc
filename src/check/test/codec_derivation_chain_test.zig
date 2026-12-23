//! Chains of generated codec derivations (design.md "Codec Derivation
//! Recurrence"): a format method whose body or `where` clause requires a
//! generated codec makes the derivation that calls it require another. The
//! chain is accepted when it recurs or ends, and rejected otherwise.

const std = @import("std");
const TestEnv = @import("TestEnv.zig");

fn expectNoErrors(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

fn expectOneError(source: []const u8, title: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError(title);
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
        \\Fmt := [Default].{
        \\    rename_field : Fmt, Str -> Str
        \\    rename_field = |_, name| name
        \\
        \\    encode_record = |state, _, write_fields| write_fields(state, |field_state, _name, write_value| write_value(field_state))
        \\
        \\    encode_str : Str, s -> Try(s, [])
        \\    encode_str = |text, state| {
        \\        A : R1
        \\        B : R2
        \\        C : R3
        \\        D : R4
        \\        if text == "a" {
        \\            (A.encoder_for(Fmt.Default))({ a: "" }, state)
        \\        } else if text == "b" {
        \\            (B.encoder_for(Fmt.Default))({ a: { a: "" } }, state)
        \\        } else if text == "c" {
        \\            (C.encoder_for(Fmt.Default))({ a: { a: { a: "" } } }, state)
        \\        } else if text == "d" {
        \\            (D.encoder_for(Fmt.Default))({ a: { a: { a: { a: "" } } } }, state)
        \\        } else {
        \\            Ok(state)
        \\        }
        \\    }
        \\}
        \\
        \\expect Fmt.encode_str("d", {}) == Ok({})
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
    try expectOneError(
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
    , "Recursive Dispatch");
}

test "codec derivation chain: format methods that encode through each other at an ever larger state are rejected" {
    try expectOneError(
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
    , "Recursive Dispatch");
}
