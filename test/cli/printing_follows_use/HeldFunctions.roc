# Constants holding functions, which other modules read at their own types.
HeldFunctions :: [].{
	show = |c| match c {
		Red => Str.inspect(c)
		Blue => Str.inspect(c)
	}

	fns = { f: |c| show(c), name: "held" }

	pair = (|c| show(c), 1.U64)

	labeled = |label| {
		(shown, _) = pair
		|c| "${label} ${shown(c)}"
	}

	through = |c| (fns.f)(c)

	each = |cs| cs.map(fns.f)

	wrapping = {
		wrap: |w| match w {
			Wrap(v) => Str.inspect((v, w))
			Bare => Str.inspect(w)
		},
	}

	through_wrapping = |w| (wrapping.wrap)(w)
}
