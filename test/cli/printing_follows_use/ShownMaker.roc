ShownMaker := [].{
	make = |id| {
		r = { id: id }
		(Str.inspect(r), r)
	}

	describe = |c| {
		n = match c {
			Red => 1
			Green => 2
		}
		(Str.inspect(c), n)
	}

	peek = |{ id } as r| {
		_ = id
		Str.inspect(r)
	}

	peek_alias = peek

	secrets = |ss| ss.map(|s| "${s.id.to_str()} ${Str.inspect(s)}")

	lights = |cs| cs.map(|c| match c {
		Red => Str.inspect(c)
		Blue => Str.inspect(c)
	})
}
