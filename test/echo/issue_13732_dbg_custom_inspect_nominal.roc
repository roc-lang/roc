# `dbg` and `Str.inspect` of a nominal whose unannotated `to_inspect`
# converts a literal whose type only the result of `List.map` decides: `U8`
# through `Str.from_utf8` for Grid, and the `Dec` default for Codes.
Grid := { grid : List(List(Bool)) }.{
	to_inspect = |grid| {
		lines = grid.grid.map(|line| Str.from_utf8(line.map(|pos| if (pos) '#' else '.')) ?? crash "unwrap")
		Str.join_with(lines, "\n")
	}
}

Codes := { items : List(Bool) }.{
	to_inspect = |codes| Str.inspect(codes.items.map(|_item| 65))
}

main! = |_args| {
	dbg Grid.({ grid: [[Bool.True, Bool.False], [Bool.False, Bool.True]] })
	echo!(Str.inspect(Codes.({ items: [Bool.True] })))
	Ok({})
}
