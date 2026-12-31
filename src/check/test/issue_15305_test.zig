//! Regression test for https://github.com/roc-lang/roc/issues/15305.
//!
//! `twice` and `thrice` each add `NearLimit` to the errors of the method they
//! call, and `walk` both calls itself and returns what `thrice` returns. The
//! error row that reaches `walk` holds `NearLimit` once, so the program checks
//! without a problem.

const TestEnv = @import("./TestEnv.zig");

test "issue 15305: a recursive method reaches two methods that add the same error" {
    var env = try TestEnv.init("Test",
        \\Walker := [Walker].{
        \\    step = |_, n| if n == 9.U64 Err(AtLimit) else Ok(n)
        \\    twice = |w, n| {
        \\        m = w.step(n)?
        \\        if m == 8 Err(NearLimit) else Ok(m)
        \\    }
        \\    thrice = |w, n| {
        \\        m = w.twice(n)?
        \\        if m == 7 Err(NearLimit) else Ok(m)
        \\    }
        \\    walk = |w, n| if n > 90 w.walk(n - 50) else w.thrice(n)
        \\}
        \\
        \\main = |n| Str.inspect(Walker.Walker.walk(n))
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 15305: the payloads of a repeated error are related before a recursive method is judged" {
    // `Near([])` leaves its item type open until the row is known to hold one
    // `Near`, whose items `thrice` makes `U64`.
    var env = try TestEnv.init("Test",
        \\Walker := [Walker].{
        \\    step = |_, n| if n == 9.U64 Err(AtLimit) else Ok(n)
        \\    twice = |w, n| {
        \\        m = w.step(n)?
        \\        if m == 8 Err(Near([])) else Ok(m)
        \\    }
        \\    thrice = |w, n| {
        \\        m = w.twice(n)?
        \\        if m == 7 Err(Near([1.U64])) else Ok(m)
        \\    }
        \\    walk = |w, n| if n > 90 w.walk(n - 50) else w.thrice(n)
        \\}
        \\
        \\main = |n| Str.inspect(Walker.Walker.walk(n))
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 15305: a recursive reference can give an encoded row a tag it already lists" {
    // `help` adds `Oops` to the errors `e` of its callback, and the callback it
    // passes back to `run` fails with `Oops` too.
    var env = try TestEnv.init("Test",
        \\Hidden(e) := [Hidden(Try(Str, e))].{
        \\    encoder_for = |encoding| |Hidden.Hidden(_), state| Str.encoder_for(encoding)("hidden", state)
        \\}
        \\
        \\run : (U64 -> Try(Str, e)), a, U64 -> Str where [a.Json.Encodable([])]
        \\run = |f, a, n| help(f, a, n)
        \\
        \\help = |f, a, n| {
        \\    attempt = |k| {
        \\        s = f(k)?
        \\        if k == 3 Err(Oops) else Ok(s)
        \\    }
        \\    r = attempt(n)
        \\    if n == 0 Json.to_str({ a, h: Hidden.Hidden(r) }) else run(|_| Err(Oops), a, n - 1)
        \\}
        \\
        \\main = run(|_| Ok("fine"), 1.U64, 0)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 15305: a method requirement can hold a repeated error when a recursive method is closed" {
    // `gen` fails with `Bad` or its callback's errors, and `walk` passes it a
    // callback that fails with `Bad` too, so `Bad` repeats in the type `walk`
    // requires of `check`.
    var env = try TestEnv.init("Test",
        \\gen : a, (U64 -> Try(U64, e)) -> Try(U64, [Bad, ..e]) where [a.check : a, (U64 -> Try(U64, e)) -> Try(U64, [Bad, ..e])]
        \\gen = |x, f| x.check(f)
        \\
        \\Walker := [Walker].{
        \\    walk = |w, x, n| if n > 90.U64 w.walk(x, n - 50) else gen(x, |k| if k == 7 Err(Bad) else Ok(k))
        \\}
        \\
        \\via = |x| Walker.Walker.walk(x, 95)
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "issue 15305: a conflicting repeated error in a recursive method is reported once" {
    // `twice` gives its `Near` a `Str`, and `thrice` gives its own a `U64`.
    var env = try TestEnv.init("Test",
        \\Walker := [Walker].{
        \\    step = |_, n| if n == 9.U64 Err(AtLimit) else Ok(n)
        \\    twice = |w, n| {
        \\        m = w.step(n)?
        \\        if m == 8 Err(Near("a".Str)) else Ok(m)
        \\    }
        \\    thrice = |w, n| {
        \\        m = w.twice(n)?
        \\        if m == 7 Err(Near(1.U64)) else Ok(m)
        \\    }
        \\    walk = |w, n| if n > 90 w.walk(n - 50) else w.thrice(n)
        \\}
        \\
        \\main = |n| Str.inspect(Walker.Walker.walk(n))
    );
    defer env.deinit();
    try env.assertOneTypeError("Conflicting Tag");
}
