//! Regression test for https://github.com/roc-lang/roc/issues/13822.
//!
//! `Token(who)` is a nominal whose parameter is phantom and which has a
//! hand-written `is_eq`. `read` returns it inside the builtin `Try`, polymorphic
//! in `who`, with an error type that is a record holding a structural tag
//! union. The program lowers to LIR under both specialization strategies.

const harness = @import("lower_to_lir_harness.zig");

const app_body =
    \\Token(who) := { access : Str }.{
    \\    is_eq : Token(who), Token(who) -> Bool
    \\    is_eq = |a, b| a.access == b.access
    \\}
    \\
    \\read : {} -> Try(Token(who), { reason : [A, B] })
    \\read = |_| Err({ reason: A })
    \\
    \\main! = |_args| {
    \\    echo!(if read({}).is_err() "err" else "ok")
    \\    Ok({})
    \\}
;

test "issue 13822: a phantom-parameter nominal with a hand-written is_eq inside Try lowers" {
    inline for (.{ .boxy, .lss }) |strategy| {
        try harness.expectLowersToLirWithOptions(app_body, .{ .specialization_strategy = strategy });
    }
}
