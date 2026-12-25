//! A derivable-method requirement whose signature no derived method has is
//! reported at the dispatch that needs it.

const TestEnv = @import("TestEnv.zig");

test "a derived encoder_for whose required signature is not an encoder is a missing method" {
    var env = try TestEnv.init("Test",
        \\stamp : r -> Str where [r.encoder_for : Str -> {}]
        \\stamp = |_| "ok"
        \\
        \\used = stamp({})
    );
    defer env.deinit();
    try env.assertOneTypeError("Missing Method");
}

test "a derived parser_for whose required signature is not a parser is a missing method" {
    var env = try TestEnv.init("Test",
        \\make : {} -> p where [p.parser_for : {} -> p]
        \\make = |_| {
        \\    P : p
        \\    P.parser_for({})
        \\}
        \\
        \\used : { a : U64 }
        \\used = make({})
    );
    defer env.deinit();
    try env.assertOneTypeError("Missing Method");
}

test "a parser derived for a record alias returns a Try in a function generic over its state" {
    var env = try TestEnv.init("Test",
        \\State := [Tag(Str), FieldValue(Str), Extra, Done]
        \\
        \\Fmt := [Default].{
        \\    rename_field : Fmt, Str -> Str
        \\    rename_field = |_, name| name.concat("!")
        \\    missing_field : Fmt, Str -> [Missing]
        \\    missing_field = |_, _| Missing
        \\    parse_str : Fmt, State -> Try({ value : Str, rest : State }, [Missing])
        \\    parse_str = |_, state| match state {
        \\        FieldValue(value) => Ok({ value, rest: Done })
        \\        _ => Err(Missing)
        \\    }
        \\    parse_record_start : Fmt, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Missing])
        \\    parse_record_start = |_, state| Ok(Uncounted(state))
        \\    parse_record_field : Fmt, Encoding.FieldName.FieldNames(_shape), State -> Try([Field({ field : Encoding.FieldName(_shape), rest : State }), TryField({ name : Str, rest : State }), TryFieldCaseless({ name : Str, rest : State }), Continue(State), Done(State)], [Missing])
        \\    parse_record_field = |_, _, state| match state {
        \\        FieldValue(_) => Ok(TryField({ name: "foo!", rest: state }))
        \\        Done => Ok(Done(state))
        \\        Tag(_) => Err(Missing)
        \\        Extra => Ok(TryField({ name: "extra", rest: state }))
        \\    }
        \\    parse_record_after_field : Fmt, State -> Try([Continue(State), Done(State)], [Missing])
        \\    parse_record_after_field = |_, state| Ok(Continue(state))
        \\    skip_record_field : Fmt, State -> Try(State, [Missing])
        \\    skip_record_field = |_, _| Ok(Done)
        \\}
        \\is_parsed = |state| {
        \\    Rec : { foo : Str }
        \\    parse_rec = Rec.parser_for(Fmt.Default)
        \\    r = parse_rec(state)
        \\    text = match r {
        \\        Ok(_) => "ok"
        \\        Err(_) => "err"
        \\    }
        \\    (text, r.is_ok())
        \\}
    );
    defer env.deinit();
    try env.assertNoErrors();
}

test "a value parsed through an alias of an enclosing type variable leaves the function generic" {
    var env = try TestEnv.init("Test",
        \\State := [Tag(Str), FieldValue(Str), Extra, Done]
        \\
        \\Fmt := [Default].{
        \\    rename_field : Fmt, Str -> Str
        \\    rename_field = |_, name| name.concat("!")
        \\    missing_field : Fmt, Str -> [Missing]
        \\    missing_field = |_, _| Missing
        \\    parse_str : Fmt, State -> Try({ value : Str, rest : State }, [Missing])
        \\    parse_str = |_, state| match state {
        \\        FieldValue(value) => Ok({ value, rest: Done })
        \\        _ => Err(Missing)
        \\    }
        \\    parse_record_start : Fmt, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Missing])
        \\    parse_record_start = |_, state| Ok(Uncounted(state))
        \\    parse_record_field : Fmt, Encoding.FieldName.FieldNames(_shape), State -> Try([Field({ field : Encoding.FieldName(_shape), rest : State }), TryField({ name : Str, rest : State }), TryFieldCaseless({ name : Str, rest : State }), Continue(State), Done(State)], [Missing])
        \\    parse_record_field = |_, _, state| match state {
        \\        FieldValue(_) => Ok(TryField({ name: "foo!", rest: state }))
        \\        Done => Ok(Done(state))
        \\        Tag(_) => Err(Missing)
        \\        Extra => Ok(TryField({ name: "extra", rest: state }))
        \\    }
        \\    parse_record_after_field : Fmt, State -> Try([Continue(State), Done(State)], [Missing])
        \\    parse_record_after_field = |_, state| Ok(Continue(state))
        \\    skip_record_field : Fmt, State -> Try(State, [Missing])
        \\    skip_record_field = |_, _| Ok(Done)
        \\}
        \\f : a, State -> Try({ foo : a }, [Missing]) where [a.parser_for : Fmt -> (State -> Try({ value : a, rest : State }, [Missing]))]
        \\f = |_, state| {
        \\    Shape : { foo : a }
        \\    parse_shape = Shape.parser_for(Fmt.Default)
        \\    match parse_shape(state) {
        \\        Ok(p) => Ok({ foo: p.value.foo })
        \\        Err(e) => Err(e)
        \\    }
        \\}
        \\
        \\used = f("x", State.Done)
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("used", "Try({ foo: Str }, [Missing])");
}

test "values parsed through type aliases are stored in other values" {
    var env = try TestEnv.init("Test",
        \\State := [Tag(Str), FieldValue(Str), Extra, Done]
        \\
        \\Fmt := [Default].{
        \\    rename_field : Fmt, Str -> Str
        \\    rename_field = |_, name| name.concat("!")
        \\    missing_field : Fmt, Str -> [Missing]
        \\    missing_field = |_, _| Missing
        \\    parse_str : Fmt, State -> Try({ value : Str, rest : State }, [Missing])
        \\    parse_str = |_, state| match state {
        \\        FieldValue(value) => Ok({ value, rest: Done })
        \\        _ => Err(Missing)
        \\    }
        \\    parse_record_start : Fmt, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [Missing])
        \\    parse_record_start = |_, state| Ok(Uncounted(state))
        \\    parse_record_field : Fmt, Encoding.FieldName.FieldNames(_shape), State -> Try([Field({ field : Encoding.FieldName(_shape), rest : State }), TryField({ name : Str, rest : State }), TryFieldCaseless({ name : Str, rest : State }), Continue(State), Done(State)], [Missing])
        \\    parse_record_field = |_, _, state| match state {
        \\        FieldValue(_) => Ok(TryField({ name: "foo!", rest: state }))
        \\        Done => Ok(Done(state))
        \\        Tag(_) => Err(Missing)
        \\        Extra => Ok(TryField({ name: "extra", rest: state }))
        \\    }
        \\    parse_record_after_field : Fmt, State -> Try([Continue(State), Done(State)], [Missing])
        \\    parse_record_after_field = |_, state| Ok(Continue(state))
        \\    skip_record_field : Fmt, State -> Try(State, [Missing])
        \\    skip_record_field = |_, _| Ok(Done)
        \\}
        \\f = |state| {
        \\    Shape : Str
        \\    Rec : { foo : Str }
        \\    parse_shape = Shape.parser_for(Fmt.Default)
        \\    parse_rec = Rec.parser_for(Fmt.Default)
        \\    match (parse_shape(state), parse_rec(state)) {
        \\        (Ok(p), Ok(r)) => Ok({ first: p.value, items: [r.value], second: r.value.foo })
        \\        (Err(e), _) => Err(e)
        \\        (_, Err(e)) => Err(e)
        \\    }
        \\}
        \\
        \\used = f(State.FieldValue("v"))
    );
    defer env.deinit();
    try env.assertNoErrors();
    try env.assertDefType("used", "[Err([Missing]), Ok({ first: Str, items: List({ foo: Str }), second: Str })]");
}

test "a format method a derived parser is missing is reported at the call through the alias in an unannotated function" {
    const source =
        \\Fmt := [Default].{}
        \\f = |state| {
        \\    Shape : { foo : Str }
        \\    parse_shape = Shape.parser_for(Fmt.Default)
        \\    match parse_shape(state) {
        \\        Ok(_) => "ok"
        \\        Err(_) => "err"
        \\    }
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Missing Method", .{ .line = 4, .start_column = 19, .end_column = 47 });
}

test "a format method a derived parser is missing is reported at the call through the alias in an annotated function" {
    const source =
        \\Fmt := [Default].{}
        \\f : {} -> Str
        \\f = |state| {
        \\    Shape : { foo : Str }
        \\    parse_shape = Shape.parser_for(Fmt.Default)
        \\    match parse_shape(state) {
        \\        Ok(_) => "ok"
        \\        Err(_) => "err"
        \\    }
        \\}
    ;
    var env = try TestEnv.init("Test", source);
    defer env.deinit();
    try env.assertOneTypeErrorHighlightsWithin("Missing Method", .{ .line = 5, .start_column = 19, .end_column = 47 });
}
