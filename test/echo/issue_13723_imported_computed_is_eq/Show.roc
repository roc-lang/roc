make_show : Str -> (a -> Str) where [a.score : a -> I64]
make_show = |prefix| |v| "${prefix}${v.score().to_str()}"

Show :: [].{
	Pip := [P, Q].{
		score : Pip -> I64
		score = |v| match v {
			P => 7.I64
			Q => 8.I64
		}

		to_inspect = make_show("pip ")
	}
}
