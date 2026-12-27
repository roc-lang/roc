# Codec methods bound to computed callables that carry `where` requirements.
make_encoder : Str -> (_ -> (a, _ -> _)) where [a.label : a -> Str]
make_encoder = |prefix| |encoding| |value, state| Json.encode_str(encoding, Str.concat(prefix, value.label()), state)

make_parser : Str -> (_ -> (_ -> Try({ value : a, rest : _ }, _))) where [a.from_label : Str -> a]
make_parser = |prefix| |encoding| |state| {
	Value : a
	parsed = Json.parse_str(encoding, state)?
	Ok({ value: Value.from_label(Str.drop_prefix(parsed.value, prefix)), rest: parsed.rest })
}

make_tagged_encoder : Str -> (_ -> (Codec.Tagged(a), _ -> _)) where [a.label : a -> Str]
make_tagged_encoder = |prefix| |encoding| |Tag(value), state| Json.encode_str(encoding, Str.concat(prefix, value.label()), state)

make_tagged_parser : Str -> (_ -> (_ -> Try({ value : Codec.Tagged(a), rest : _ }, _))) where [a.from_label : Str -> a]
make_tagged_parser = |prefix| |encoding| |state| {
	Value : a
	parsed = Json.parse_str(encoding, state)?
	Ok({ value: Tag(Value.from_label(Str.drop_prefix(parsed.value, prefix))), rest: parsed.rest })
}

make_encode : U64 -> (a, U64 -> Try(U64, [])) where [a.count_utf8_bytes : a -> U64]
make_encode = |extra| |value, state| Ok(state + extra + value.count_utf8_bytes())

Codec :: [].{
	Token := [Red, Blue].{
		label : Token -> Str
		label = |token| match token {
			Red => "red"
			Blue => "blue"
		}

		from_label : Str -> Token
		from_label = |text| if text == "red" Token.Red else Token.Blue

		encoder_for = make_encoder("t:")
		parser_for = make_parser("t:")
	}

	# A nominal whose computed codecs need a requirement on its own argument.
	Tagged(a) := [Tag(a)].{
		encoder_for = make_tagged_encoder("g:")
		parser_for = make_tagged_parser("g:")
	}

	# A format whose own method is computed: it counts bytes.
	Counter := [Counter].{
		rename_field : Counter, Str -> Str
		rename_field = |_, name| name

		encode_record : U64, U64, (U64, (U64, Str, (U64 -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])) -> Try(U64, [])
		encode_record = |state, _, write_fields| write_fields(state, |field_state, _, write_value| write_value(field_state))

		encode_str = make_encode(100)
	}
}
