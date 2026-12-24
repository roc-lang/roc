ParserTagPayloadProtocol :: [].{}

Token := [TagName(Str), Start, Next, Finish, StrValue(Str), U64Value(U64)].{
	is_eq : _
}

ParseErr := [Invalid].{
	is_eq : _
}

Format := [Default].{
	parse_tag_start : Format, List(Token) -> Try({ tag : Str, container : {}, rest : List(Token) }, ParseErr)
	parse_tag_start = |_, state|
		match state {
			[TagName(tag), .. as rest] => Ok({ tag, container: {}, rest })
			_ => Err(Invalid)
		}

	parse_tag_payload : Format, {}, List(Token), U64, U64 -> Try(List(Token), ParseErr)
	parse_tag_payload = |_, _, state, index, count|
		if count != 2 {
			Err(Invalid)
		} else if index == 0 {
			consume(state, Start)
		} else {
			consume(state, Next)
		}

	parse_tag_end : Format, {}, List(Token), U64 -> Try(List(Token), ParseErr)
	parse_tag_end = |_, _, state, count|
		if count == 2 consume(state, Finish) else Err(Invalid)

	unknown_tag : Format, {}, List(Token), Str -> ParseErr
	unknown_tag = |_, _, _, _| Invalid

	parse_str : Format, List(Token) -> Try({ value : Str, rest : List(Token) }, ParseErr)
	parse_str = |_, state|
		match state {
			[StrValue(value), .. as rest] => Ok({ value, rest })
			_ => Err(Invalid)
		}

	parse_u64 : Format, List(Token) -> Try({ value : U64, rest : List(Token) }, ParseErr)
	parse_u64 = |_, state|
		match state {
			[U64Value(value), .. as rest] => Ok({ value, rest })
			_ => Err(Invalid)
		}
}

consume : List(Token), Token -> Try(List(Token), ParseErr)
consume = |state, expected|
	match state {
		[first, .. as rest] => if first == expected Ok(rest) else Err(Invalid)
		_ => Err(Invalid)
	}

parse : List(Token) -> Try(a, ParseErr)
	where [
		a.parser_for : Format -> (List(Token) -> Try({ value : a, rest : List(Token) }, ParseErr)),
	]
parse = |input| {
	Shape : a
	parse_shape = Shape.parser_for(Format.Default)
	parsed = parse_shape(input)?
	if List.is_empty(parsed.rest) Ok(parsed.value) else Err(Invalid)
}

expect {
	result : Try([Pair(Str, U64)], ParseErr)
	result = parse([TagName("Pair"), Start, StrValue("x"), Next, U64Value(9), Finish])

	result == Ok(Pair("x", 9))
}

expect {
	result : Try([Pair(Str, U64)], ParseErr)
	result = parse([TagName("Pair"), Start, StrValue("x"), Finish, U64Value(9), Finish])

	result == Err(Invalid)
}
