EncoderForTags :: [].{}

Format := [Default].{
	encode_tag_start : List(Str), Str, U64 -> Try({ container : {}, rest : List(Str) }, [])
	encode_tag_start = |state, name, count| {
		count_text = if count == 2 "two" else "other"
		started = List.append(List.append(List.append(state, "tag"), name), count_text)
		Ok({ container: {}, rest: started })
	}

	encode_tag_payload : {}, List(Str) -> Try({ container : {}, rest : List(Str) }, [])
	encode_tag_payload = |_, state| Ok({ container: {}, rest: List.append(state, "payload") })

	encode_tag_end : {}, List(Str) -> Try(List(Str), [])
	encode_tag_end = |_, state| Ok(state)

	encode_str : Str, List(Str) -> Try(List(Str), [])
	encode_str = |_, state| Ok(List.append(state, "str"))

	encode_u64 : U64, List(Str) -> Try(List(Str), [])
	encode_u64 = |_, state| Ok(List.append(state, "u64"))
}

encode : value -> Try(List(Str), [])
	where [
		value.encoder_for : Format -> (value, List(Str) -> Try(List(Str), [])),
	]
encode = |value| {
	Shape : value
	encode_value = Shape.encoder_for(Format.Default)
	encode_value(value, [])
}

expect {
	value : [Pair(Str, U64)]
	value = Pair("x", 9)

	encode(value) == Ok(["tag", "Pair", "two", "payload", "str", "payload", "u64"])
}

expect encode("Pair") == Ok(["str"])
