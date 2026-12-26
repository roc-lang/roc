LiteralCustomConversions := {}

# A custom type whose backing is a builtin number, and whose conversion maps
# every numeral to 100.
Hundred := I64.{
	from_numeral : Numeral -> Try(Hundred, [InvalidNumeral(Str)])
	from_numeral = |_| Ok(Hundred.(100))

	is_eq : Hundred, Hundred -> Bool
	is_eq = |Hundred.(left), Hundred.(right)| left == right
}

# A custom type whose backing is Str, and whose conversion appends to the quote.
Shout := Str.{
	from_quote : Str -> Try(Shout, [BadQuotedBytes(Str)])
	from_quote = |text| Ok(Shout.(text.concat("!")))

	is_eq : Shout, Shout -> Bool
	is_eq = |Shout.(left), Shout.(right)| left == right
}

numeral_matches : Hundred -> Bool
numeral_matches = |value| match value {
	5 => Bool.True
	_ => Bool.False
}

quote_matches : Shout -> Bool
quote_matches = |value| match value {
	"a" => Bool.True
	_ => Bool.False
}

expect numeral_matches(Hundred.(100))

expect !numeral_matches(Hundred.(5))

expect quote_matches(Shout.("a!"))

expect !quote_matches(Shout.("a"))

# The same conversions for a literal operand of a generic comparison.
numeral_pair_matches = |value| (value, 1.U8) == (5, 1.U8)

quote_pair_matches = |value| (value, 1.U8) == ("a", 1.U8)

expect numeral_pair_matches(Hundred.(100))

expect !numeral_pair_matches(Hundred.(5))

expect quote_pair_matches(Shout.("a!"))

expect !quote_pair_matches(Shout.("a"))

# A custom type with a type argument its conversion does not determine.
Tagged(a) := { id : I64, items : List(a) }.{
	from_numeral : Numeral -> Try(Tagged(a), [InvalidNumeral(Str)])
	from_numeral = |_| Ok({ id: 7, items: [] })

	is_eq : Tagged(a), Tagged(a) -> Bool
	is_eq = |left, right| left.id == right.id
}

# Nothing calls these functions, so no use gives their literal patterns a type.
expect {
	dbg (
		|x| match x {
			0 => 1.U64
			_ => 2
		}
	)
	dbg (
		|x| match x {
			"a" => 1.U64
			_ => 2
		}
	)
	dbg (
		|x| match x {
			(0, "a") => 1.U64
			_ => 2
		}
	)
	dbg (
		|x| match x {
			[0, .., 1] => 1.U64
			_ => 2
		}
	)
	dbg (
		|x| match x {
			0 => 1
			Tagged.({ id, .. }) => id
		}
	)
	Bool.True
}
