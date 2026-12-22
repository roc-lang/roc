//! Regression tests for https://github.com/roc-lang/roc/issues/14076: a `dbg`
//! that inspects a never-called polymorphic lambda whose parameter is matched
//! against a numeral or string literal pattern checks cleanly and lowers
//! through post-check Monotype under the specializing strategy, as it does
//! under Boxy.

const std = @import("std");
const expectLowersToLir = @import("lower_to_lir_harness.zig").expectLowersToLir;

test "issue 14076: dbg of an uncalled lambda matching a numeral pattern lowers" {
    try expectLowersToLir(
        \\p = dbg (|x| match x { 0 => {}, _ => {} })
        \\
        \\main! = |_args| {
        \\    _ = p
        \\    Ok({})
        \\}
        \\
    );
}

test "issue 14076: dbg of an uncalled lambda inside main! matching a numeral pattern lowers" {
    try expectLowersToLir(
        \\main! = |_args| {
        \\    _ = dbg (|x| match x { 0 => {}, _ => {} })
        \\    Ok({})
        \\}
        \\
    );
}

test "issue 14076: dbg of an uncalled lambda with a numeral parameter pattern lowers" {
    try expectLowersToLir(
        \\p = dbg |0| {}
        \\
        \\main! = |_args| {
        \\    _ = p
        \\    Ok({})
        \\}
        \\
    );
}

test "issue 14076: dbg of an uncalled lambda with a string parameter pattern lowers" {
    try expectLowersToLir(
        \\p = dbg |""| {}
        \\
        \\main! = |_args| {
        \\    _ = p
        \\    Ok({})
        \\}
        \\
    );
}
