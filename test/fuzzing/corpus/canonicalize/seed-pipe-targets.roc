Mod := [Tag].{
	id = |x| x
}

run_pipes = |x| {
	a = x
		|> Mod.id()
		|> (Mod.Tag)
	b = (x |> Mod.id()).0
	c = for item in [1, 2] {
		item |> (break)
	}
	(a, b, c)
}
#