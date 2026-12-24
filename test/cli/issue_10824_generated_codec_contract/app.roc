app [Model, main] { pf: platform "platform/main.roc" }

Fmt := [F].{
    rename_field : Fmt, Str -> Str
    rename_field = |_, name| name

    encode_record_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
    encode_record_start = |state, _| Ok({ container: {}, rest: state })

    encode_record_field : {}, U64, Str -> Try({ container : {}, rest : U64 }, [])
    encode_record_field = |_, state, _name| Ok({ container: {}, rest: state })

    encode_record_end : {}, U64 -> Try(U64, [])
    encode_record_end = |_, state| Ok(state)

    encode_u64 : U64, U64 -> Try(U64, [])
    encode_u64 = |_value, state| Ok(state)
}

Item := [Only].{
    encoder_for : Fmt -> (Item, U64 -> Try(U64, []))
    encoder_for = |_fmt| |_value, state| Ok(state)
}

Model : {
    count : U64,
    item : Item,
}

encode_value : value -> Try(U64, [])
    where [
        value.encoder_for : Fmt -> (value, U64 -> Try(U64, [])),
    ]
encode_value = |value| {
    Shape : value
    go = Shape.encoder_for(Fmt.F)
    go(value, 0)
}

# There is no initial value to choose this model's fields and numeric type.
modify : Model -> Model
modify = |m| { ..m, count: 1 }

main = {
    modify,
    encode: |m| encode_value(m),
}
