//! Regression tests for https://github.com/roc-lang/roc/issues/15073.
//!
//! A variable an enclosing function's parameter reaches belongs to that
//! function, so no function inside it quantifies the variable (design.md "Def
//! Checking Order"). Were the tail of `p0`'s error row quantified by `outer`
//! below, each use of `outer` would have its own copy, and `run`'s result
//! would not name the errors `p0` still holds.

const TestEnv = @import("./TestEnv.zig");

const run_source =
    \\also = |p0| {
    \\    _ = p0.map_err(|_| Td("lit"))?
    \\    _ = p0?
    \\    p0
    \\}
    \\
    \\run = |p0| {
    \\    outer = || {
    \\        _ = p0.map_err(|_| Ta("lit"))?
    \\        inner = || {
    \\            _ = also(p0)?
    \\            v = p0?
    \\            if v == "z" Err(Tb(v)) else Ok("lit")
    \\        }
    \\        inner()
    \\    }
    \\    outer()
    \\}
    \\
    \\arg : Try(Str, [Ta(Str), Tb(Str), Td(Str), Zed(U64)])
    \\arg = Err(Zed(7))
    \\
;

test "issue 15073 - a local function's result keeps the errors of the enclosing function's argument" {
    var env = try TestEnv.init("Test", run_source ++
        \\
        \\code : U64
        \\code = match run(arg) {
        \\    Ok(_) => 1
        \\    Err(Ta(_)) => 2
        \\    Err(Tb(_)) => 3
        \\    Err(Td(_)) => 4
        \\}
    );
    defer env.deinit();

    try env.assertOneTypeError("Non Exhaustive Match");
}

test "issue 15073 - a match naming the argument's remaining error is exhaustive" {
    var env = try TestEnv.init("Test", run_source ++
        \\
        \\code : U64
        \\code = match run(arg) {
        \\    Ok(_) => 1
        \\    Err(Ta(_)) => 2
        \\    Err(Tb(_)) => 3
        \\    Err(Td(_)) => 4
        \\    Err(Zed(_)) => 5
        \\}
    );
    defer env.deinit();

    try env.assertNoErrors();
}
