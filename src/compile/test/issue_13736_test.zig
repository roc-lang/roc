//! Regression test for https://github.com/roc-lang/roc/issues/13736.
//!
//! `m.a.set(0, s) ?? m.a` passes `m.a` to `set` and reads `m.a` again on the
//! `Err` path, while the item `s` stays live after the call because it also
//! becomes `b`. The program must lower to LIR and pass ARC certification under
//! every specialization strategy, as `roc build --opt=dev` and `roc test` do.

const base = @import("base");
const harness = @import("lower_to_lir_harness.zig");

const strategies = [_]base.SpecializationStrategy{ .lss, .boxy };

test "issue 13736: list field set whose Err path reads the field again while the set item stays live lowers" {
    inline for (strategies) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\update : { a : List(Str), b : Str }, Str -> { a : List(Str), b : Str }
            \\update = |m, s| { a: m.a.set(0, s) ?? m.a, b: s }
            \\
            \\main! = |args| {
            \\    r = update({ a: ["a"], b: "b" }, args.len().to_str())
            \\    echo!("${r.a.first() ?? "?"} ${r.b}\n")
            \\    Ok({})
            \\}
        , .{ .specialization_strategy = strategy });
    }
}

test "issue 13736: list field set whose Err path reads the only refcounted field again while the set item stays live lowers" {
    inline for (strategies) |strategy| {
        try harness.expectLowersToLirWithOptions(
            \\update : { a : List(Str), b : Bool }, Str -> { a : List(Str), b : Bool }
            \\update = |m, s| { a: m.a.set(0, s) ?? m.a, b: s.is_empty() }
            \\
            \\main! = |args| {
            \\    r = update({ a: ["a"], b: Bool.False }, args.len().to_str())
            \\    echo!("${r.a.first() ?? "?"}\n")
            \\    Ok({})
            \\}
        , .{ .specialization_strategy = strategy });
    }
}
