//! Regression test for issue #13431: https://github.com/roc-lang/roc/issues/13431
//!
//! A builtin `Try` whose error is neither `[Null]` nor `[Missing]` is an
//! ordinary tag union to its derived parser, so a tuple in either payload is
//! part of the parsed shape. A tuple's generated parser reports a wrong element
//! count through the format's own tuple methods, never `invalid_value`.

const expectLowersToLir = @import("lower_to_lir_harness.zig").expectLowersToLir;

test "issue 13431: derived parser for a Try with a tuple in its Ok payload lowers to LIR" {
    try expectLowersToLir(
        \\main! = |_args| {
        \\    parsed : Try(Try((I8, I8), [Leaf]), [InvalidJson(Str)])
        \\    parsed = Json.parse("1")
        \\    _ = parsed
        \\    Ok({})
        \\}
    );
}

test "issue 13431: derived parser for a Try with a tuple in its Err payload lowers to LIR" {
    try expectLowersToLir(
        \\main! = |_args| {
        \\    parsed : Try(Try(I8, [E((I8, I8))]), [InvalidJson(Str)])
        \\    parsed = Json.parse("1")
        \\    _ = parsed
        \\    Ok({})
        \\}
    );
}

test "issue 13431: derived parser for a record field holding a Try with a tuple payload lowers to LIR" {
    try expectLowersToLir(
        \\main! = |_args| {
        \\    parsed : Try({ field : Try((Str, Str), [Leaf, Other]) }, [InvalidJson(Str)])
        \\    parsed = Json.parse("1")
        \\    _ = parsed
        \\    Ok({})
        \\}
    );
}
