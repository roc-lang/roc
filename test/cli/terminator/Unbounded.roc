Unbounded :: [].{
	numbers : U64 -> Iter(U64)
	numbers = |n| {
		make = Iter.custom
		make(n, Err(Unknown), |i| Ok((i, i)))
	}

	read : U64, (U64 => Try((U8, U64), [NoMore])) -> Stream(U8)
	read = |n, advance!| Stream.custom(n, Ok(1), advance!)

	repeat : List(U8) -> Iter(U8)
	repeat = |xs| xs.cycle()
}
