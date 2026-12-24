# A format says where an unknown tag was from what `parse_tag_start` returned.

Words := { words : List(Str), index : U64 }

Format := [Default].{
	parse_tag_start : Format, Words -> Try({ tag : Str, container : { at : U64 }, rest : Words }, [Bad(Str)])
	parse_tag_start = |_, Words.({ words, index })|
		match words {
			[tag, .. as rest] => Ok({ tag, container: { at: index }, rest: Words.{ words: rest, index: index + 1 } })
			[] => Err(Bad("no tag at word ${index.to_str()}"))
		}

	parse_tag_payload : Format, { at : U64 }, Words, U64, U64 -> Try(Words, [Bad(Str)])
	parse_tag_payload = |_, _, state, _, _| Ok(state)

	parse_tag_end : Format, { at : U64 }, Words, U64 -> Try(Words, [Bad(Str)])
	parse_tag_end = |_, _, state, _| Ok(state)

	unknown_tag : Format, { at : U64 }, Words, Str -> [Bad(Str)]
	unknown_tag = |_, { at }, Words.({ index, .. }), name| Bad("${name} at word ${at.to_str()}, before word ${index.to_str()}")
}

Shape := [Dot, Pair(Shape, Shape)].{
	parser_for : _
}

read : Str -> Str
read = |text| {
	parse = Shape.parser_for(Format.Default)
	match parse(Words.{ words: text.split_on(" "), index: 0 }) {
		Ok({ value, rest: _ }) => Str.inspect(value)
		Err(Bad(message)) => message
	}
}

main! = |args| {
	echo!("${read(args.first() ?? "")}\n")
	Ok({})
}
