# repro for https://github.com/roc-lang/roc/issues/14168
# `P` can parse a `Str` but not a `U64`, so only the second use of `parse` is
# rejected. The rejection belongs to that use: the first one still runs.
P := {}.{
	parse_str : P, Str -> Try({ value : Str, rest : Str }, [])
	parse_str = |_, s| Ok({ value: s, rest: "" })
}

parse : Str -> Try(a, []) where [a.parser_for : P -> (Str -> Try({ value : a, rest : Str }, []))]
parse = |str| {
	T : a
	parser = T.parser_for({})
	{ value, .. } = parser(str)?
	Ok(value)
}

main! = |_args| {
	good : Try(Str, [])
	good = parse("hi")
	echo!("good: ${Str.inspect(good)}\n")
	bad : Try(U64, [])
	bad = parse("7")
	echo!("bad: ${Str.inspect(bad)}\n")
	Ok({})
}
