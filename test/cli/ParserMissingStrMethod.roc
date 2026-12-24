ParserMissingStrMethod :: [].{}

Format := [Default].{
	missing_field : Format, Str -> [FormatError]
	missing_field = |_, _| FormatError

	rename_field : Format, Str -> Str
	rename_field = |_, name| name

	parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [FormatError])
	parse_record_start = |_, state| Ok(Uncounted(state))

	parse_record_field : Format,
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
	parse_record_field = |_, _, state| Ok(Done(state))

	parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [FormatError])
	parse_record_after_field = |_, state| Ok(Continue(state))

	skip_record_field : Format, State -> Try(State, [FormatError])
	skip_record_field = |_, state| Ok(state)

	parse_tag_start : Format, State -> Try({ tag : Str, container : {}, rest : State }, [FormatError])
	parse_tag_start = |_, _| Err(FormatError)

	parse_tag_payload : Format, {}, State, U64, U64 -> Try(State, [FormatError])
	parse_tag_payload = |_, _, state, _, _| Ok(state)

	parse_tag_end : Format, {}, State, U64 -> Try(State, [FormatError])
	parse_tag_end = |_, _, state, _| Ok(state)

	unknown_tag : Format, {}, State, Str -> [FormatError]
	unknown_tag = |_, _, _, _| FormatError
}

State := [Present(Str)]

parse : Str -> Try(a, [FormatError])
	where [
		a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [FormatError])),
	]
parse = |input| {
	Shape : a
	parse_shape = Shape.parser_for(Format.Default)
	parsed = parse_shape(State.Present(input))?
	Ok(parsed.value)
}

main : Try({ aaa : Str, choice : [One(Str)] }, [FormatError])
main = parse("One")
