ParserMismatchedTagError :: [].{}

Format := {}.{
	parse_tag_start : Format, Str -> Try({ tag : Str, container : {}, rest : Str }, [Syntax(Str)])
	parse_tag_start = |_, state| Ok({ tag: "Item", container: {}, rest: state })

	# Every method of a format fails with the parser's own error.
	parse_tag_payload : Format, {}, Str, U64, U64 -> Try(Str, [Other(Str), Third])
	parse_tag_payload = |_, _, state, _, _| Ok(state)

	parse_tag_end : Format, {}, Str, U64 -> Try(Str, [Syntax(Str)])
	parse_tag_end = |_, _, state, _| Ok(state)

	unknown_tag : Format, {}, Str, Str -> [Syntax(Str)]
	unknown_tag = |_, _, _, _| Syntax("unknown")
}

Payload := {}.{
	parser_for : Format -> (Str -> Try({ value : Payload, rest : Str }, [Syntax(Str)]))
	parser_for = |_| |_| Err(Syntax("child"))
}

expect {
	Shape : [Item(Payload)]
	parse = Shape.parser_for(Format.{})
	match parse("") {
		Err(Syntax("child")) => True
		_ => False
	}
}
