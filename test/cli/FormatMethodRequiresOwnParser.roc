FormatMethodRequiresOwnParser :: [].{}

Rec : { name : Str }

# Every operation uses the complete format-owned error. The format itself
# constructs missing-field errors; derivation does not add an error tag.
ParseError : [Bad, MissingRequiredField(Str)]

# A format whose string method asks, through its own `where` clause, for the
# parser of its state. The state is the record being parsed, so the record's
# generated parser calls a method that calls that same parser.
Fmt := [Default].{
	missing_field : Fmt, Str -> ParseError
	missing_field = |_, name| MissingRequiredField(name)

	rename_field : Fmt, Str -> Str
	rename_field = |_, name| name

	parse_record_start : Fmt, s -> Try([Counted({ len : U64, rest : s }), Uncounted(s)], ParseError)
	parse_record_start = |_, state| Ok(Uncounted(state))

	parse_record_field : Fmt,
	Encoding.FieldName.FieldNames(_shape),
	s -> Try(
		[
			Field({ field : Encoding.FieldName(_shape), rest : s }),
			TryField({ name : Str, rest : s }),
			TryFieldCaseless({ name : Str, rest : s }),
			Continue(s),
			Done(s),
		],
		ParseError,
	)
	parse_record_field = |_, _, state| Ok(Done(state))

	parse_record_after_field : Fmt, s -> Try([Continue(s), Done(s)], ParseError)
	parse_record_after_field = |_, state| Ok(Done(state))

	skip_record_field : Fmt, s -> Try(s, ParseError)
	skip_record_field = |_, state| Ok(state)

	parse_str : Fmt, s -> Try({ value : Str, rest : s }, ParseError)
		where [s.parser_for : Fmt -> (s -> Try({ value : s, rest : s }, ParseError))]
	parse_str = |fmt, state| {
		Shape : s
		parsed = Shape.parser_for(fmt)(state)?
		Ok({ value: "", rest: parsed.rest })
	}

	invalid_value : Fmt, s -> ParseError
	invalid_value = |_, _| Bad
}

# The same format declared in a function body, whose string method names the
# body's type variable, so the method is a local procedure of the body.
make_parser : a -> (Rec -> Try({ value : Rec, rest : Rec }, ParseError))
make_parser = |_x| {
	LocalFmt := [Default].{
		missing_field : LocalFmt, Str -> ParseError
		missing_field = |_, name| MissingRequiredField(name)

		rename_field : LocalFmt, Str -> Str
		rename_field = |_, name| name

		parse_record_start : LocalFmt, s -> Try([Counted({ len : U64, rest : s }), Uncounted(s)], ParseError)
		parse_record_start = |_, state| Ok(Uncounted(state))

		parse_record_field : LocalFmt,
		Encoding.FieldName.FieldNames(_shape),
		s -> Try(
			[
				Field({ field : Encoding.FieldName(_shape), rest : s }),
				TryField({ name : Str, rest : s }),
				TryFieldCaseless({ name : Str, rest : s }),
				Continue(s),
				Done(s),
			],
			ParseError,
		)
		parse_record_field = |_, _, state| Ok(Done(state))

		parse_record_after_field : LocalFmt, s -> Try([Continue(s), Done(s)], ParseError)
		parse_record_after_field = |_, state| Ok(Done(state))

		skip_record_field : LocalFmt, s -> Try(s, ParseError)
		skip_record_field = |_, state| Ok(state)

		parse_str : LocalFmt, s -> Try({ value : Str, rest : s }, ParseError)
			where [s.parser_for : LocalFmt -> (s -> Try({ value : s, rest : s }, ParseError))]
		parse_str = |fmt, state| {
			empty : List(a)
			empty = []
			_unused = List.len(empty)
			Shape : s
			parsed = Shape.parser_for(fmt)(state)?
			Ok({ value: "", rest: parsed.rest })
		}

		invalid_value : LocalFmt, s -> ParseError
		invalid_value = |_, _| Bad
	}
	parser_of : value -> (Rec -> Try({ value : value, rest : Rec }, ParseError))
		where [value.parser_for : LocalFmt -> (Rec -> Try({ value : value, rest : Rec }, ParseError))]
	parser_of = |_sample| {
		Shape : value
		|st| Shape.parser_for(LocalFmt.Default)(st)
	}
	sample_name : Str
	sample_name = ""
	parser_of({ name: sample_name })
}

parse_rec : Rec -> Try({ value : Rec, rest : Rec }, ParseError)
parse_rec = |state| {
	Shape : Rec
	Shape.parser_for(Fmt.Default)(state)
}

# The alias spells the record out, and the parser it makes is called at once.
parse_spelled_out : { name : Str } -> Try({ value : { name : Str }, rest : { name : Str } }, ParseError)
parse_spelled_out = |state| {
	Shape : { name : Str }
	Shape.parser_for(Fmt.Default)(state)
}

# Every record field is reported missing, as this format lists none.
expect parse_rec({ name: "x" }) == Err(MissingRequiredField("name"))

expect make_parser(5.U64)({ name: "x" }) == Err(MissingRequiredField("name"))

expect make_parser("y")({ name: "x" }) == Err(MissingRequiredField("name"))

expect parse_spelled_out({ name: "x" }) == Err(MissingRequiredField("name"))
