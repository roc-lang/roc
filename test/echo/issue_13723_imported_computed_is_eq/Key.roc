make_eq : U64 -> (a, a -> Bool) where [a.code : a -> U64]
make_eq = |seed| |a, b| a.code() + seed == b.code() + seed

make_hash : U64 -> (a, Hasher -> Hasher) where [a.code : a -> U64]
make_hash = |seed| |value, hasher| hasher.write_u64(value.code() + seed)

Key := [A, B, C].{
	code : Key -> U64
	code = |key| match key {
		A => 1
		B => 2
		C => 1
	}

	is_eq = make_eq(1)
	to_hash = make_hash(7)
}
