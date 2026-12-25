Helper :: {}.{
	check : I64 -> Bool
	check = |x| {
		expect x == 2
		True
	}
}

expect Helper.check(1)
