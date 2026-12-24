EncoderForTopLevelStored :: [].{}

Format := [Default].{
	rename_field : Format, Str -> Str
	rename_field = |_, name|
		if Str.is_eq(name, "foo_bar") {
			"foo-bar"
		} else {
			name
		}

	encode_record_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_record_start = |state, _| Ok({ container: {}, rest: state + 1 })

	encode_record_field : {}, U64, Str -> Try({ container : {}, rest : U64 }, [])
	encode_record_field = |_, state, name| Ok({ container: {}, rest: state + Str.count_utf8_bytes(name) })

	encode_record_end : {}, U64 -> Try(U64, [])
	encode_record_end = |_, state| Ok(state + 2)

	encode_str : Str, U64 -> Try(U64, [])
	encode_str = |text, state| Ok(state + Str.count_utf8_bytes(text))

	encode_u64 : U64, U64 -> Try(U64, [])
	encode_u64 = |number, state| Ok(state + number)
}

Value : { count : U64, foo_bar : Str }

value : Value
value = { count: 7, foo_bar: "abc" }

encoder_for_value : value -> (value, U64 -> Try(U64, []))
	where [
		value.encoder_for : Format -> (value, U64 -> Try(U64, [])),
	]
encoder_for_value = |_| {
	Shape : value
	Shape.encoder_for(Format.Default)
}

encode_stored : Value, U64 -> Try(U64, [])
encode_stored = encoder_for_value(value)

expect encode_stored(value, 0) == Ok(25)
