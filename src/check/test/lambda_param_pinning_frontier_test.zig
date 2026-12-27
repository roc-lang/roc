//! What can still pin an unresolved receiver (design.md "Generalized rank is
//! not evidence that an edge can pin a constrained var"). A body-required
//! `where` contract a use copies can run on the type alone, and a lambda's
//! caller can supply a value of the parameter's type that leaves the receiver
//! open (an empty list, an `Err`, a function value), so a lambda parameter
//! never pins it, wherever the use is and whether or not the lambda is ever
//! called. Neither does the receiver reaching the instantiated function's own
//! arguments. Such a use is reported as a missing method, exactly as the same
//! function written with `match` is, and never reaches lowering as a dispatch
//! on a value that can never exist. A dispatch on a value of the receiver's
//! type needs that value, so lambda parameters still pin it.

const TestEnv = @import("TestEnv.zig");

const unresolved = "never resolved to a concrete type";

/// Assert the source checks with exactly one missing-method report.
fn expectMissingMethod(source: []const u8, expected_substring: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeProblemMsgContains("Missing Method", expected_substring);
}

/// Assert the source checks with a missing-method report among its problems.
/// The constant `Json.parse` scrutinee and an `Ok` branch nothing produces
/// also draw warnings, which are not under test here.
fn expectMissingMethodAmongWarnings(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertHasTypeError("Missing Method");
}

/// Assert the source checks with no problems.
fn expectAccepted(source: []const u8) TestEnv.TestEnvError!void {
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "a method call on a map_ok callback's parameter does not pin the parser the use outside it copied" {
    try expectMissingMethod(
        \\parse_dropped : Str -> Try(List(U64), [InvalidJson(Str)])
        \\parse_dropped = |text| Json.parse(text).map_ok(|l| l.drop_last(1))
    , "This `parser_for` call is on a value of type `a`, which never resolved to a concrete type");
}

test "the match form of the same function is rejected the same way" {
    try expectMissingMethod(
        \\parse_dropped : Str -> Try(List(U64), [InvalidJson(Str)])
        \\parse_dropped = |text| match Json.parse(text) {
        \\    Ok(l) => Ok(l.drop_last(1))
        \\    Err(e) => Err(e)
        \\}
    , "This `parser_for` call is on a value of type `a`, which never resolved to a concrete type");
}

test "a map_ok callback whose result type says nothing about its parameter leaves the parser unpinned" {
    try expectMissingMethod(
        \\parse_len : Str -> Try(U64, [InvalidJson(Str)])
        \\parse_len = |text| Json.parse(text).map_ok(|l| l.len())
    , unresolved);
}

test "a map_both callback's parameter does not pin the parser the use outside it copied" {
    try expectMissingMethod(
        \\parse_both : Str -> Try(List(U64), [InvalidJson(Str)])
        \\parse_both = |text| Json.parse(text).map_both(|l| l.drop_last(1), |e| e)
    , unresolved);
}

test "a callback's parameter does not pin a parser another callback's body holds" {
    try expectMissingMethod(
        \\lengths : List(Str) -> List(U64)
        \\lengths = |texts| texts.map(|t| Json.parse(t)).map(|r| match r {
        \\    Ok(l) => l.len()
        \\    Err(_) => 0
        \\})
    , unresolved);
}

test "a never-called outer lambda holding the map_ok form does not pin the parser" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\
        \\n = ignore(|t| Json.parse(t).map_ok(|l| l.drop_last(1)))
    , unresolved);
}

test "an encoder use inside a lambda its caller calls with an empty list is rejected" {
    try expectMissingMethod(
        \\run = |f| f([])
        \\
        \\s = run(|l| Json.to_str(l))
    , unresolved);
}

test "a parser use inside a lambda its caller calls with an empty list is rejected" {
    try expectMissingMethod(
        \\run = |f| f([])
        \\
        \\n = run(|l| match Json.parse("1") {
        \\    Ok(x) => List.len(List.append(l, x))
        \\    Err(_) => 0
        \\})
    , unresolved);
}

test "a parser use inside a lambda its caller calls with a function value is rejected" {
    try expectMissingMethod(
        \\apply_ignore = |f| f(|_| 0)
        \\
        \\n = apply_ignore(|g| match Json.parse("1") {
        \\    Ok(x) => g(x)
        \\    Err(_) => 0
        \\})
    , unresolved);
}

test "a parser use inside a lambda passed through several calls before one supplies an empty list is rejected" {
    try expectMissingMethod(
        \\run = |f| f([])
        \\pass = |f| run(f)
        \\pass2 = |f| pass(f)
        \\
        \\n = pass2(|l| match Json.parse("1") {
        \\    Ok(x) => List.len(List.append(l, x))
        \\    Err(_) => 0
        \\})
    , unresolved);
}

test "a parser use inside a lambda its caller calls with an Err is rejected" {
    try expectMissingMethodAmongWarnings(
        \\run = |f| f(Err(Nope))
        \\
        \\n = run(|t| match Json.parse("1") {
        \\    Ok(x) => match t {
        \\        Ok(y) => List.len([x, y])
        \\        Err(_) => 1
        \\    }
        \\    Err(_) => 0
        \\})
    );
}

test "a parser use inside an immediately applied lambda is rejected" {
    try expectMissingMethod(
        \\n = (|l| match Json.parse("1") {
        \\    Ok(x) => List.len(List.append(l, x))
        \\    Err(_) => 0
        \\})([])
    , unresolved);
}

test "a sum whose items only the iterated argument reaches is rejected" {
    try expectMissingMethod(
        \\run = |f| f([])
        \\
        \\n = run(|xs| {
        \\    _s = Iter.sum(List.iter(xs))
        \\    0
        \\})
    , unresolved);
}

test "a sum called as a method whose items only the iterated argument reaches is rejected" {
    try expectMissingMethod(
        \\run = |f| f([])
        \\
        \\n = run(|xs| {
        \\    _s = xs.iter().sum()
        \\    0
        \\})
    , unresolved);
}

test "a body-required use inside a lambda nothing calls is rejected" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\
        \\out = ignore(|v| Json.to_str(v))
    , unresolved);
}

test "a body-required use inside a nested lambda nothing calls is rejected" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\
        \\out = ignore(|v| ignore(|_w| Json.to_str(v)))
    , unresolved);
}

test "a body-required use inside a lambda nothing calls is rejected in a function body" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\
        \\held = |{}| ignore(|v| Json.to_str(v))
    , unresolved);
}

test "a forwarded conditional callee in a lambda nothing calls is rejected in a function body" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\
        \\held = |b| ignore(|v| (if b Json.to_str else Json.to_str)(v))
    , unresolved);
}

test "a forwarded block callee in a lambda nothing calls is rejected in a function body" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\
        \\held = |{}| ignore(|v| ({
        \\    _ = 0
        \\    Json.to_str
        \\})(v))
    , unresolved);
}

test "a forwarded match callee in a lambda nothing calls is rejected in a function body" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\
        \\held = |t| ignore(|v| (match t {
        \\    True => Json.to_str
        \\    False => Json.to_str
        \\})(v))
    , unresolved);
}

test "a body-required use passed to an inner lambda in a function body is rejected" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\
        \\held = |{}| ignore(|v| (|f| f(v))(Json.to_str))
    , unresolved);
}

test "a body-required use passed to an apply helper in a function body is rejected" {
    try expectMissingMethod(
        \\ignore = |_f| 0
        \\apply = |f, x| f(x)
        \\
        \\held = |{}| ignore(|v| apply(Json.to_str, v))
    , unresolved);
}

test "a body-required use passed to List.map over a lambda parameter in a function body is rejected" {
    try expectMissingMethod(
        \\run = |f| f([])
        \\
        \\held = |{}| run(|xs| List.map(xs, Json.to_str))
    , unresolved);
}

test "a callback that calls the payload's type's function by name determines the payload" {
    try expectAccepted(
        \\parse_explicit : Str -> Try(List(U64), [InvalidJson(Str)])
        \\parse_explicit = |text| Json.parse(text).map_ok(|l| List.drop_last(l, 1))
    );
}

test "a definition's own parameter pins a body-required use" {
    try expectAccepted(
        \\encode_all = |v| Json.to_str(v)
        \\
        \\out = encode_all([1.U64])
    );
}

test "a nested generalized where-clause helper called with an enclosing parameter stays accepted" {
    try expectAccepted(
        \\run : a -> a where [a.go : a -> a]
        \\run = |x| x.go()
        \\
        \\wrap = |y| {
        \\    go2 = |z| run(z)
        \\    go2(y)
        \\}
    );
}

test "a never-called lambda's parameter pins a method call its body holds" {
    try expectAccepted(
        \\ignore = |_f| 0
        \\
        \\out = ignore(|x| x.to_str())
    );
}

test "a lambda parameter pins a value dispatch derived outside the lambda" {
    try expectAccepted(
        \\Foo(a) := [Bar(a), Baz].{
        \\    is_eq : _
        \\}
        \\
        \\combine : Foo(a), Foo(b), (a, b -> c) -> Foo(c)
        \\combine = |ma, mb, f|
        \\    match (ma, mb) {
        \\        (Bar(a), Bar(b)) => Bar(f(a, b))
        \\        _ => Baz
        \\    }
        \\
        \\same = combine(Baz, Baz, |a, b| a + b) == Baz
    );
}

test "uncalled generalized helper with chained where constraints through a transparent alias stays accepted" {
    try expectAccepted(
        \\Wrap(a) : a
        \\
        \\step : Wrap(b) -> List(a) where [b.next : b -> c, c.emit : c -> a]
        \\step = |x| [x.next().emit()]
        \\
        \\ignore = |_| 0
        \\held = |_| ignore(step)
    );
}

test "uncalled generalized helper whose chained where constraint sits inside a structured arg is rejected" {
    try expectMissingMethodAmongWarnings(
        \\step : List(b) -> List(a) where [b.next : b -> c, c.emit : c -> a]
        \\step = |xs| match xs {
        \\    [x, ..] => [x.next().emit()]
        \\    [] => []
        \\}
        \\
        \\ignore = |_| 0
        \\held = |_| ignore(step)
    );
}
