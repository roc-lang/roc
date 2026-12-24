EncoderForEmptyRecordNoFieldMethods :: [].{}

Format := [Default].{
	encode_record_start : U64, U64 -> Try({ container : {}, rest : U64 }, [])
	encode_record_start = |state, _| Ok({ container: {}, rest: state + 1 })

	encode_record_field : {}, U64, Str -> Try({ container : {}, rest : U64 }, [])
	encode_record_field = |_, state, _| Ok({ container: {}, rest: state })

	encode_record_end : {}, U64 -> Try(U64, [])
	encode_record_end = |_, state| Ok(state + 2)
}

encode : value -> Try(U64, [])
	where [
		value.encoder_for : Format -> (value, U64 -> Try(U64, [])),
	]
encode = |value| {
	Shape : value
	encode_value = Shape.encoder_for(Format.Default)
	encode_value(value, 0)
}

expect encode({}) == Ok(3)
