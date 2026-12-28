//! Regression tests for issue 13959.

const TestEnv = @import("./TestEnv.zig");

// https://github.com/roc-lang/roc/issues/13959
//
// A name a record pattern binds has the field's type as soon as the pattern
// is related to a value whose type decides the field (design.md "Field
// Kinds", related pattern destructure binding). A method called on it is
// then resolved before its arguments are checked, as one called on a
// parameter is, so a list mixing a string literal and a tag is checked
// against the method's `List(Opt)` parameter, where `Opt` converts from a
// string.

const decls =
    \\Opt := [Value(Str), First].{
    \\    from_quote : Str -> Try(Opt, [BadQuotedBytes(Str)])
    \\    from_quote = |text| Ok(Value(text))
    \\}
    \\
    \\Thing := { name : Str }.{
    \\    pick : Thing, List(Opt) -> Str
    \\    pick = |thing, _opts| thing.name
    \\}
    \\
;

test "issue 13959: method call with mixed literal and tag list on a record-destructured receiver checks" {
    const source = decls ++
        \\use : { thing : Thing } -> Str
        \\use = |{ thing }| thing.pick(["Red", First])
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 13959: method call with mixed literal and tag list on a plain receiver checks" {
    const source = decls ++
        \\use : Thing -> Str
        \\use = |thing| thing.pick(["Red", First])
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 13959: method call on a name a destructure statement binds checks" {
    const source = decls ++
        \\use : { thing : Thing } -> Str
        \\use = |r| {
        \\    { thing } = r
        \\    thing.pick([First, "Red"])
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 13959: method call on a name a match branch destructures checks" {
    const source = decls ++
        \\use : { thing : Thing } -> Str
        \\use = |r| match r {
        \\    { thing } => thing.pick(["Red", First])
        \\}
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 13959: method call with mixed number literal and tag list on a record-destructured receiver checks" {
    const source =
        \\Opt := [Label(Str), Index(U64)].{
        \\    from_numeral : Numeral -> Try(Opt, [InvalidNumeral(Str)])
        \\    from_numeral = |_| Ok(Index(0))
        \\}
        \\
        \\Thing := { name : Str }.{
        \\    pick : Thing, List(Opt) -> Str
        \\    pick = |thing, _opts| thing.name
        \\}
        \\
        \\use : { thing : Thing } -> Str
        \\use = |{ thing }| thing.pick([2, Label("x")])
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertNoErrors();
}

test "issue 13959: a destructured name whose field kind is undetermined still waits" {
    // Nothing states the record's type, so the method is not known while the
    // arguments are checked: the literal and the tag form a plain tag union,
    // which never converts from a string.
    const source = decls ++
        \\use = |{ thing }| thing.pick(["Red", First])
    ;
    var test_env = try TestEnv.init("Test", source);
    defer test_env.deinit();
    try test_env.assertOneTypeError("Type Mismatch");
}
