# A format method calls its format's rigid payload as a function, a type
# error that leaves the stored function's `_shape` undetermined in the
# generated parser's constructor type, as PhantomFieldNamesFormat.roc does
# without the error. The test reports the error and stops at the rejected call.

RigidFieldNamesFormat(f) := [Default(f)].{
    missing_field : RigidFieldNamesFormat(f), Str -> [FormatError]
    missing_field = |_, _| FormatError

    rename_field : RigidFieldNamesFormat(f), Str -> Str
    rename_field = |_, name| name

    parse_str : RigidFieldNamesFormat(f), State -> Try({ value : Str, rest : State }, [FormatError])
    parse_str = |_, state|
        match state {
            Present(value) => Ok({ value, rest: Done })
            Done => Err(FormatError)
        }

    parse_record_start : RigidFieldNamesFormat(f), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    parse_record_start = |_, state| Ok(Uncounted(state))

    parse_record_field : RigidFieldNamesFormat(f),
    Encoding.FieldName.FieldNames(_shape),
    State -> Try(
        [
            Field({ field : Encoding.FieldName(_shape), rest : State }),
            TryField({ name : Str, rest : State }),
            TryFieldCaseless({ name : Str, rest : State }),
            Continue(State),
            Done(State),
        ],
        [FormatError],
    )
    parse_record_field = |format, fields, state|
        match state {
            Present(_) => {
                ok = match format {
                    Default(bound) => bound(fields) == 7
                }
                if ok {
                    match List.from_iter(fields.iter()).first() {
                        Ok(field) => Ok(Field({ field, rest: state }))
                        Err(_) => Err(FormatError)
                    }
                } else {
                    Err(FormatError)
                }
            }
            Done => Ok(Done(state))
        }

    parse_record_after_field : RigidFieldNamesFormat(f), State -> Try([Continue(State), Done(State)], [FormatError])
    parse_record_after_field = |_, state| Ok(Continue(state))

    skip_record_field : RigidFieldNamesFormat(f), State -> Try(State, [FormatError])
    skip_record_field = |_, _| Ok(Done)
}

State := [Present(Str), Done]

count_names : Encoding.FieldName.FieldNames(shape) -> U64
count_names = |_| 3

parse : RigidFieldNamesFormat(f), Str -> Try(a, [FormatError])
    where [
        a.parser_for : RigidFieldNamesFormat(f) -> (State -> Try({ value : a, rest : State }, [FormatError])),
    ]
parse = |format, input| {
    Shape : a
    parse_shape = Shape.parser_for(format)
    parsed = parse_shape(State.Present(input))?
    Ok(parsed.value)
}

expect {
    r : Try({ foo_bar : Str }, [FormatError])
    r = parse(RigidFieldNamesFormat.Default(count_names), "point-free")
    Str.inspect(r) == "Ok({ foo_bar: \"point-free\" })"
}
