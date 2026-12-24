EncoderForTopLevelStoredOptionalField :: [].{}

Format := [Default].{
	rename_field : Format, Str -> Str
	rename_field = |_, name|
		if Str.is_eq(name, "foo_bar") {
			"foo-bar"
		} else {
			name
		}

	encode_record_start : List(Str), U64 -> Try({ container : {}, rest : List(Str) }, [])
	encode_record_start = |state, _| Ok({ container: {}, rest: List.append(state, "record") })

	encode_record_field : {}, List(Str), Str -> Try({ container : {}, rest : List(Str) }, [])
	encode_record_field = |_, state, name| Ok({ container: {}, rest: List.append(state, name) })

	encode_record_end : {}, List(Str) -> Try(List(Str), [])
	encode_record_end = |_, state| Ok(List.append(state, "end"))

	encode_str : Str, List(Str) -> Try(List(Str), [])
	encode_str = |text, state| Ok(List.append(state, text))

	encode_u64 : U64, List(Str) -> Try(List(Str), [])
	encode_u64 = |number, state| Ok(List.append(state, number.to_str()))
}

Value : { count : U64, foo_bar : Str, note ?: Str }

value : Value
value = { count: 7, foo_bar: "abc" }

encoder_for_value : value -> (value, List(Str) -> Try(List(Str), []))
	where [
		value.encoder_for : Format -> (value, List(Str) -> Try(List(Str), [])),
	]
encoder_for_value = |_| {
	Shape : value
	Shape.encoder_for(Format.Default)
}

encode_stored : Value, List(Str) -> Try(List(Str), [])
encode_stored = encoder_for_value(value)

# A `List(Str)` accumulator rather than the summed `U64` this fixture used
# first: addition is order-insensitive, so the old `== Ok(25)` held under any
# field order and under a `rename_field` that did nothing. This pins both the
# order the generated encoder visits fields in and the rename of `foo_bar`,
# and it leaves the unset `note ?:` field visibly absent.
expect encode_stored(value, []) == Ok(["record", "count", "7", "foo-bar", "abc", "end"])
