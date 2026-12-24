ParserTagUnionRuntime :: [].{}

Format := [Default].{
	parse_str : Format, State -> Try({ value : Str, rest : State }, [MissingRequired])
	parse_str = |_, state|
		match state {
			FieldValue(value) => Ok({ value, rest: Done })
			_ => Err(MissingRequired)
		}

	parse_record_start : Format, State -> Try([Counted({ len : U64, rest : State }), Uncounted(State)], [MissingRequired])
	parse_record_start = |_, state| Ok(Uncounted(state))

	parse_record_field : Format, Encoding.FieldName.FieldNames(_shape), State -> Try(
		[
			Field({ field : Encoding.FieldName(_shape), rest : State }),
			TryField({ name : Str, rest : State }),
			TryFieldCaseless({ name : Str, rest : State }),
			Continue(State),
			Done(State),
		],
		[MissingRequired],
	)
	parse_record_field = |_, _, state|
		match state {
			FieldValue(_) => Ok(TryField({ name: "foo", rest: state }))
			Done => Ok(Done(state))
			Tag(_) => Err(MissingRequired)
		}

	parse_record_after_field : Format, State -> Try([Continue(State), Done(State)], [MissingRequired])
	parse_record_after_field = |_, state| Ok(Continue(state))

	skip_record_field : Format, State -> Try(State, [MissingRequired])
	skip_record_field = |_, _| Ok(Done)

	missing_field : Format, Str -> [MissingRequired]
	missing_field = |_, _| MissingRequired

	rename_field : Format, Str -> Str
	rename_field = |_, name| name

	parse_tag_start : Format, State -> Try({ tag : Str, container : {}, rest : State }, [MissingRequired])
	parse_tag_start = |_, state|
		match state {
			Tag(tag) => Ok({ tag, container: {}, rest: State.FieldValue("payload") })
			_ => Err(MissingRequired)
		}

	parse_tag_payload : Format, {}, State, U64, U64 -> Try(State, [MissingRequired])
	parse_tag_payload = |_, _, state, _, _| Ok(state)

	parse_tag_end : Format, {}, State, U64 -> Try(State, [MissingRequired])
	parse_tag_end = |_, _, state, _| Ok(state)

	unknown_tag : Format, {}, State, Str -> [MissingRequired]
	unknown_tag = |_, _, _, _| MissingRequired
}

State := [Tag(Str), FieldValue(Str), Done]

parse : Str -> Try(a, [MissingRequired])
	where [
		a.parser_for : Format -> (State -> Try({ value : a, rest : State }, [MissingRequired])),
	]
parse = |input| {
	Shape : a
	parse_shape = Shape.parser_for(Format.Default)
	parsed = parse_shape(State.Tag(input))?
	Ok(parsed.value)
}

main : Try([One({ foo : Str }), Two], [MissingRequired])
main = parse("One")

expect main == Ok(One({ foo: "payload" }))
