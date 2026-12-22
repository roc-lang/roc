//! repro for https://github.com/roc-lang/roc/issues/14009
//! A `?` on a callback whose error row is `[DbErr(Str), ..others]` checks
//! cleanly inside a function whose result row is
//! `[NotFound, DbErr(Str), ..others]`, since every tag the callback can fail
//! with is in the result row.

const TestEnv = @import("TestEnv.zig");

test "issue 14009: ? on a callback whose error row ends in the rigid tail checks when the function adds its own tag" {
    var env = try TestEnv.init("Save",
        \\Save := [].{
        \\    lookup : I64 -> Try(I64, [NotFound])
        \\    lookup = |n| if n == 0 Err(NotFound) else Ok(n)
        \\
        \\    save : I64, (I64 -> Try({}, [DbErr(Str), ..others])) -> Try({}, [NotFound, DbErr(Str), ..others])
        \\    save = |n, step| {
        \\        found = lookup(n)?
        \\        step(found)?
        \\        Ok({})
        \\    }
        \\
        \\    queue : I64 -> Try({}, [DbErr(Str), JobErr(Str)])
        \\    queue = |n| if n == 1 Err(DbErr("locked")) else if n == 2 Err(JobErr("full")) else Ok({})
        \\
        \\    run : I64 -> Try({}, [NotFound, DbErr(Str), JobErr(Str)])
        \\    run = |n| save(n, queue)
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 14009: ? on a callback whose error row ends in the rigid tail is rejected when the result lacks one of its tags" {
    var env = try TestEnv.init("Save",
        \\Save := [].{
        \\    save : I64, (I64 -> Try({}, [DbErr(Str), ..others])) -> Try({}, [NotFound, ..others])
        \\    save = |n, step| {
        \\        step(n)?
        \\        Ok({})
        \\    }
        \\}
    );
    defer env.deinit();
    try env.assertOneTypeError("TYPE MISMATCH");
}
