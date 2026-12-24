## The byte format a worker task's input and error cross in.
Wire := [].{

	Enc : List(U8)

	Error : [Malformed]

	a.Sendable :
		where [
			a.encoder_for : Format -> (a, Enc -> Try(Enc, [])),
			a.parser_for : Format -> (List(U8) -> Try({ value : a, rest : List(U8) }, Error)),
		]

	encode : a -> List(U8) where [a.Sendable]
	encode = |value| {
		Shape : a
		encode_shape = Shape.encoder_for(Format.Default)
		match encode_shape(value, []) {
			Ok(bytes) => bytes
		}
	}

	decode : List(U8) -> Try(a, Error) where [a.Sendable]
	decode = |bytes| {
		Shape : a
		parse_shape = Shape.parser_for(Format.Default)
		read = parse_shape(bytes)?
		if (read.rest.is_empty()) Ok(read.value) else Err(Malformed)
	}

	Format := [Default].{

		encode_u8 : U8, Enc -> Try(Enc, [])
		encode_u8 = |value, state| Ok(state.append(value))

		parse_u8 : Format, List(U8) -> Try({ value : U8, rest : List(U8) }, Error)
		parse_u8 = |_, state| match state {
			[value, .. as rest] => Ok({ value, rest })
			_ => Err(Malformed)
		}
	}
}
