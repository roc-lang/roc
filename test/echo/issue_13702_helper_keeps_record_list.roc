# repro for https://github.com/roc-lang/roc/issues/13702
#
# Each helper keeps a list of the record it is given, in its result or inside
# another value. Updating the record's list afterwards must copy it, so what
# the helper kept still holds 0.
make = |n| {
	size = (n |> pad |> pad |> pad |> pad |> pad) + 1
	{ bytes: List.repeat(n.to_u8_wrap(), 100000), name: Str.repeat("a", size) }
}

# Enough work that calls of the helpers are not inlined.
pad = |x| x + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0 + 0

grab = |s, n| {
	x = (n |> pad |> pad |> pad |> pad |> pad) + 0
	if x == 77 {
		[]
	} else {
		s.bytes
	}
}

wrap = |bytes, n| {
	x = (n |> pad |> pad |> pad |> pad |> pad) + 0
	if x == 77 {
		[]
	} else {
		bytes
	}
}

store = |s, n| if n == 0 {
	[s.bytes]
} else {
	store(s, n - 1)
}

# Lends its record on to the helper that keeps the list.
lend = |s, n| {
	x = (n |> pad |> pad |> pad |> pad |> pad) + 0
	if x == 77 {
		[]
	} else {
		grab(s, n + 1)
	}
}

lend_inner = |o, n| {
	x = (n |> pad |> pad |> pad |> pad |> pad) + 0
	if x == 77 {
		[]
	} else {
		lend(o.inner, n + 1)
	}
}

show = |old, new| "${(old.get(1) ?? 7).to_str()}/${(new.get(1) ?? 7).to_str()}"

main! = |args| {
	n = args.len() * 0

	a = make(n)
	a_kept = grab(a, n)
	a_new = a.bytes.set(1, 9)?

	b = make(n)
	b_kept = wrap(b.bytes, n)
	b_new = b.bytes.set(1, 9)?

	c = make(n)
	c_kept = store(c, n + 3)
	c_new = c.bytes.set(1, 9)?

	d = make(n)
	d_kept = [d.bytes]
	d_new = d.bytes.set(1, 9)?

	e = make(n)
	e_kept = lend(e, n)
	e_new = e.bytes.set(1, 9)?

	f = { inner: make(n), extra: List.repeat(n, 1000) }
	f_kept = lend_inner(f, n)
	f_new = f.inner.bytes.set(1, 9)?

	echo!("${show(a_kept, a_new)} ${show(b_kept, b_new)} ${show(c_kept.get(0)?, c_new)} ${show(d_kept.get(0)?, d_new)} ${show(e_kept, e_new)} ${show(f_kept, f_new)}")
	Ok({})
}
