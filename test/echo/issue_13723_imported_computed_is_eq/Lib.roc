make_eq : I64 -> (a, a -> Bool) where [a.score : a -> I64]
make_eq = |bias| |a, b| (a.score() + bias) == (b.score() + bias)

Lib :: [].{
	Nom := [A, B].{
		score : Nom -> I64
		score = |v| match v {
			A => 1.I64
			B => 2.I64
		}

		is_eq = make_eq(1.I64)
	}
}
