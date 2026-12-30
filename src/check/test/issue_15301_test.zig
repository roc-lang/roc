//! Regression tests for https://github.com/roc-lang/roc/issues/15301.
//!
//! Two tag rows that end in one open tail relate by that tail taking the tags
//! of both (design.md "Row Union Normalization").

const TestEnv = @import("./TestEnv.zig");

const shared_tail_source =
    \\pair : [..e] -> ([First, ..e], [Second, ..e])
    \\pair = |_| (First, Second)
    \\
    \\both = |seed| {
    \\    (a, b) = pair(seed)
    \\    [a, b]
    \\}
    \\
;

test "issue 15301 - functions passing on one argument's errors return in one list" {
    var env = try TestEnv.init("Test",
        \\both = |source| {
        \\    first = || {
        \\        _ = source?
        \\        Err(First)
        \\    }
        \\    second = || {
        \\        _ = source?
        \\        Err(Second)
        \\    }
        \\    [first(), second()]
        \\}
        \\
        \\arg : Try({}, [First, Second, Boom(U8)])
        \\arg = Err(Boom(3))
        \\
        \\codes : List(U64)
        \\codes = both(arg).map(|item| match item {
        \\    Ok(_) => 1
        \\    Err(First) => 2
        \\    Err(Second) => 3
        \\    Err(Boom(_)) => 4
        \\})
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15301 - a tail two tag rows share takes a row holding both their tags" {
    var env = try TestEnv.init("Test", shared_tail_source ++
        \\
        \\rest : [First, Second, Third]
        \\rest = Third
        \\
        \\rows : List([First, Second, Third])
        \\rows = both(rest)
    );
    defer env.deinit();

    try env.assertNoErrors();
}

test "issue 15301 - a parameter whose closed row lacks the tags cannot be the tail two tag rows share" {
    var env = try TestEnv.init("Test", shared_tail_source ++
        \\
        \\rows : [Third] -> List([First, Second, Third])
        \\rows = |seed| both(seed)
    );
    defer env.deinit();

    try env.assertOneTypeError("Type Mismatch");
}

test "issue 15301 - record rows sharing a rest cannot each name a field the other lacks" {
    var env = try TestEnv.init("Test",
        \\pair : { ..r } -> ({ a : U8, ..r }, { b : U8, ..r })
        \\pair = |_| { crash "not called" }
        \\
        \\both = |rest| {
        \\    (a, b) = pair(rest)
        \\    [a, b]
        \\}
    );
    defer env.deinit();

    try env.assertOneTypeError("Type Mismatch");
}
