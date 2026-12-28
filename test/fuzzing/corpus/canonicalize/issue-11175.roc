Pt := { depth : U8, n : U64 }.{
	f : Pt -> U8

	f = |3| match s {
		Pt([a]) => a
		_ => 0
	}
}
