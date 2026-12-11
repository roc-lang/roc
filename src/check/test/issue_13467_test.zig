//! Regression tests for https://github.com/roc-lang/roc/issues/13467.
//!
//! An unannotated function propagates a method call's error with `?` and also
//! returns a tag that method can fail with, so its inferred error row is
//! composed onto the method's error row. An annotated local value then reads
//! that function's result before the method's dispatch resolves, and the
//! method's row, which repeats a tag the composed row already lists, settles
//! only afterwards.

const TestEnv = @import("./TestEnv.zig");

const prelude =
    \\Repro := [].{}
    \\
    \\Source := { n : U64 }.{
    \\    read : Source -> Try(U64, [Bad, Interrupted])
    \\    read = |s| Ok(s.n)
    \\}
    \\
    \\check : U64 -> Try(U64, [Bad, Closed])
    \\check = |n| Ok(n)
    \\
    \\run = |source| {
    \\    m = source.read()?
    \\    match check(m) {
    \\        Ok(k) => Ok(k)
    \\        Err(Bad) => Err(Bad)
    \\        Err(Closed) => Err(Serve)
    \\    }
    \\}
    \\
;

test "issue 13467 - an annotated local reads the composed row before the method resolves" {
    var test_env = try TestEnv.init("Repro", prelude ++
        \\direct : Source -> Try(U64, [Bad, Interrupted, Serve])
        \\direct = |source| {
        \\    ran : Try(U64, [Bad, Interrupted, Serve])
        \\    ran = run(source)
        \\    ran
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try test_env.assertDefType("direct", "Source -> Try(U64, [Bad, Interrupted, Serve])");
}

test "issue 13467 - the composed row joins the method's own row under one annotation" {
    var test_env = try TestEnv.init("Repro", prelude ++
        \\either : Bool, Source -> Try(U64, [Bad, Interrupted, Serve])
        \\either = |flag, source| {
        \\    ran : Try(U64, [Bad, Interrupted, Serve])
        \\    ran = if flag source.read() else run(source)
        \\    ran
        \\}
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try test_env.assertDefType("either", "Bool, Source -> Try(U64, [Bad, Interrupted, Serve])");
}
