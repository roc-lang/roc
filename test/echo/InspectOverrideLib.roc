InspectOverrideLib := [].{
	Count := { count : U64 }.{
		to_inspect = |c| "N(${(c.count + 1).to_str()})"
	}

	Enc := { inner : { x : U8 } }.{
		to_inspect = |e| Json.to_str({ inner: e.inner, n: 2 })
	}

	Gen(a) := { v : a, n : U8 }.{
		to_inspect = |g| "G(${(g.n + 1).to_str()})"
	}

	show = |n, v| {
		Local := [L(U8)].{
			to_inspect = |_l| show(0, 7)
		}
		if (n == 0) Json.to_str({ v: v }) else Str.inspect([Local.L(1)]).concat(Json.to_str({ v: v }))
	}
}
