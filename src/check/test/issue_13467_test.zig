//! Regression tests for https://github.com/roc-lang/roc/issues/13467.
//!
//! An unannotated function propagates a method call's error with `?` and also
//! returns a tag that method can fail with, so its inferred error row is
//! composed onto the method's error row. An annotated local value or a closed
//! annotated parameter then reads that function's result before the method's
//! dispatch resolves, and the method's row, which repeats a tag the composed
//! row already lists, settles only afterwards.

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

const describe =
    \\describe : Try(U64, [Bad, Interrupted, Serve]) -> Str
    \\describe = |ran|
    \\    match ran {
    \\        Ok(v) => v.to_str()
    \\        Err(_) => "err"
    \\    }
    \\
;

test "issue 13467 - a closed parameter reads the composed row before the method resolves" {
    var test_env = try TestEnv.init("Repro", prelude ++ describe ++
        \\closed_arg : Source -> Str
        \\closed_arg = |source| describe(run(source))
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try test_env.assertDefType("closed_arg", "Source -> Str");
}

test "issue 13467 - a closed parameter reads a callback's forwarded row before the callback is checked" {
    var test_env = try TestEnv.init("Repro",
        \\Repro := [].{}
        \\
        \\read_src : U64 -> Try(U64, [Bad, Interrupted])
        \\read_src = |n| Ok(n)
        \\
        \\check : U64 -> Try(U64, [Bad, Closed])
        \\check = |n| Ok(n)
        \\
        \\run_cb = |f| {
        \\    m = f({})?
        \\    match check(m) {
        \\        Ok(k) => Ok(k)
        \\        Err(Bad) => Err(Bad)
        \\        Err(Closed) => Err(Serve)
        \\    }
        \\}
        \\
    ++ describe ++
        \\closed_arg : U64 -> Str
        \\closed_arg = |n| describe(run_cb(|{}| read_src(n)))
    );
    defer test_env.deinit();

    try test_env.assertNoErrors();
    try test_env.assertDefType("closed_arg", "U64 -> Str");
}

test "issue 13467 - a use whose annotation omits a method's tag is rejected beside a use that lists it" {
    var test_env = try TestEnv.init("Repro", prelude ++
        \\narrow : Source -> Try(U64, [Bad, Serve])
        \\narrow = |source| {
        \\    ran : Try(U64, [Bad, Serve])
        \\    ran = run(source)
        \\    ran
        \\}
        \\
        \\wide : Bool, Source -> Try(U64, [Bad, Interrupted, Serve])
        \\wide = |flag, source| {
        \\    ran : Try(U64, [Bad, Interrupted, Serve])
        \\    ran = if flag run(source) else run(source)
        \\    ran
        \\}
    );
    defer test_env.deinit();

    try test_env.assertOneTypeError("Type Mismatch");
}

test "issue 13467 - a closed parameter whose row omits a method's tag rejects the argument" {
    var test_env = try TestEnv.init("Repro", prelude ++
        \\describe_narrow : Try(U64, [Bad, Serve]) -> Str
        \\describe_narrow = |ran|
        \\    match ran {
        \\        Ok(v) => v.to_str()
        \\        Err(_) => "err"
        \\    }
        \\
        \\closed_arg : Source -> Str
        \\closed_arg = |source| describe_narrow(run(source))
    );
    defer test_env.deinit();

    try test_env.assertOneTypeProblemMsgContains("Type Mismatch", "Try(U64, [Bad, Interrupted, Serve])");
}
