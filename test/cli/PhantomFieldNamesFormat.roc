# A format stores a function over field names that its methods never tie to
# the field names they receive, so the function's `_shape` stays undetermined
# in the generated parser's constructor type. That variable is no variable of
# the parser's codec family: the field-names representation never holds it.

PhantomFieldNamesFormat(f) := [Default(f)].{
    missing_field : PhantomFieldNamesFormat(f), Str -> [FormatError]
    missing_field = |_, _| FormatError

    rename_field : PhantomFieldNamesFormat(f), Str -> Str
    rename_field = |_, name| name

    parse_str : PhantomFieldNamesFormat(f), State -> Try({ value : Str, rest : State }, [FormatError])
    parse_str = |_, state|
        match state {
            Present(value) => Ok({ value, rest: Done })
            Done => Err(FormatError)
        }

    parse_record_start : PhantomFieldNamesFormat(f), State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
    parse_record_start = |_, state| Ok(Uncounted(state))

    parse_record_field : PhantomFieldNamesFormat(f),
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
                    Default(_bound) => Bool.True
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

    parse_record_after_field : PhantomFieldNamesFormat(f), State -> Try([Continue(State), Done(State)], [FormatError])
    parse_record_after_field = |_, state| Ok(Continue(state))

    skip_record_field : PhantomFieldNamesFormat(f), State -> Try(State, [FormatError])
    skip_record_field = |_, _| Ok(Done)
}

State := [Present(Str), Done]

count_names : Encoding.FieldName.FieldNames(shape) -> U64
count_names = |_| 3

parse : PhantomFieldNamesFormat(f), Str -> Try(a, [FormatError])
    where [
        a.parser_for : PhantomFieldNamesFormat(f) -> (State -> Try({ value : a, rest : State }, [FormatError])),
    ]
parse = |format, input| {
    Shape : a
    parse_shape = Shape.parser_for(format)
    parsed = parse_shape(State.Present(input))?
    Ok(parsed.value)
}

expect {
    r : Try({ foo_bar : Str }, [FormatError])
    r = parse(PhantomFieldNamesFormat.Default(count_names), "point-free")
    Str.inspect(r) == "Ok({ foo_bar: \"point-free\" })"
}
