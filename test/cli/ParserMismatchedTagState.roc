ParserMismatchedTagState :: [].{}

Format := {}.{
	parse_tag_start : Format, U64 -> Try({ tag : Str, container : {}, rest : Str }, [Syntax(Str)])
	parse_tag_start = |_, _| Ok({ tag: "Item", container: {}, rest: "" })

	parse_tag_payload : Format, {}, U64, U64, U64 -> Try(U64, [Syntax(Str)])
	parse_tag_payload = |_, _, state, _, _| Ok(state)

	parse_tag_end : Format, {}, U64, U64 -> Try(U64, [Syntax(Str)])
	parse_tag_end = |_, _, state, _| Ok(state)

	unknown_tag : Format, {}, U64, Str -> [Syntax(Str)]
	unknown_tag = |_, _, _, _| Syntax("unknown")
}

Payload := {}.{
	parser_for : Format -> (U64 -> Try({ value : Payload, rest : U64 }, [Syntax(Str)]))
	parser_for = |_| |_| Err(Syntax("child"))
}

expect {
	Shape : [Item(Payload)]
	parse = Shape.parser_for(Format.{})
	match parse(0.U64) {
		Err(Syntax("child")) => True
		_ => False
	}
}
