# Functions nested in one whose type variable they share. Each reads what the
# variable's methods are from the enclosing function, however its own type or
# requirements mention the variable.
ret = |str, i| {
	g0 = |p| if (str == "a${p}b") str else str
	g1 = |p| if ("x${p}" == str) str else str
	(g0(i), g1(i), str)
}

list = |str, i| {
	g0 = |p| [str, "a${p}b"]
	g1 = |p, q| (q, [str, "c${p}d"])
	(g0(i), g1(i, 1.U8), g1(i, "s"))
}

conc = |r, t| {
	g0 = |s| { v: r.to_str().concat(s), w: r }
	g1 = |s| if (r.to_str().concat(s) == "") r else r
	(g0(t).v, g0(".").v, g1(t))
}

deep = |str, i| {
	g0 = |p| {
		k = |q| if (str == "a${q}b") str else "z"
		j = |q, w| (k(q), k(p), w == str)
		j(p, "a1b")
	}
	(g0(i), g0("2"))
}

two = |a, b, t| {
	g0 = |p| if (a == b) { l: a, r: b, p } else { l: b, r: a, p }
	g1 = |p| [g0(p).l, g0(t).r]
	(g1(1.U8), g1("x"))
}

rec = |x, n| {
	k = |y| if (y == x) y else rec(y, 0)
	if (n == 0) k(x) else rec(k(x), n - 1)
}

main! = |_| {
	Ok({})
}

expect ret("a1b", "1") == ("a1b", "a1b", "a1b")
expect list("s", "1") == (["s", "a1b"], (1, ["s", "c1d"]), ("s", ["s", "c1d"]))
expect conc(7.U8, "!") == ("7!", "7.", 7)
expect conc("q", "!") == ("q!", "q.", "q")
expect deep("a1b", "1") == (("a1b", "a1b", Bool.True), ("z", "z", Bool.True))
expect two(1.U8, 2, 5.U16) == ([2, 1], [2, 1])
expect two("a", "a", 5.U16) == (["a", "a"], ["a", "a"])
expect rec("a", 3.U64) == "a"
expect rec(4.I32, 3.U64) == 4

mid = |r, t| {
	h = |s| {
		z = "."
		k = |_| r.to_str().concat(z)
		if (s == t) k({}) else k({})
	}
	h(t)
}

mid_interpolated = |r, t| {
	h = |s| {
		k = |p| r == "a${p}b"
		if (s == t) k(s) else k(t)
	}
	h(t)
}

mid_compared = |r, t| {
	h = |s| {
		k = |p| r == p
		j = |p| k(p) and r != p
		[k(s), j(s), k(t)]
	}
	(h(t), h(r), r)
}

expect mid(1.U8, "x") == "1."
expect mid_interpolated("axb", "x")
expect mid_interpolated("axb", "y") == Bool.False
expect mid_compared(1.U8, 2) == ([Bool.False, Bool.False, Bool.False], [Bool.True, Bool.False, Bool.False], 1)
expect mid_compared("a", "b") == ([Bool.False, Bool.False, Bool.False], [Bool.True, Bool.False, Bool.False], "a")

esc = |r, t| {
	g0 = |s| { v: r.to_str().concat(s), w: r }
	a = g0(t).v
	b = g0(".").v
	(g0, a, b)
}

esci = |str, i| {
	g0 = |p| if (str == "a${p}b") str else str
	g1 = |p| "x${p}" == str
	(g0, g0(i), g1)
}

make = |str| |p| if (str == "a${p}b") str else "n"

expect {
	(f, a, b) = esc(7.U8, "!")
	(f("?").v, f("?").w, a, b) == ("7?", 7, "7!", "7.")
}

expect {
	(f, a, h) = esci("a1b", "1")
	(f("2"), a, h("1")) == ("a1b", "a1b", Bool.False)
}

expect make("a1b")("1") == "a1b"

enclosing_result = |x, n, sep| {
	k = |y| enclosing_result(y, 0, same(y)) == enclosing_result(y, 0, same(y))
	if (n == 0) x else if (k(x)) enclosing_result(x, n - 1, sep) else x
}

same = |y| y

expect enclosing_result("a", 2.U64, "b") == "a"
expect enclosing_result(7.U8, 2.U64, 3) == 7

enclosing_interpolated = |x, n| {
	k = |y| enclosing_interpolated(y, 0) == "a${n.to_str()}b"
	if (n == 0) x else if (k(x)) enclosing_interpolated(x, n - 1) else x
}

enclosing_quoted = |x, n| {
	k = |y| enclosing_quoted(y, 0) == "q"
	if (n == 0) x else if (k(x)) enclosing_quoted(x, n - 1) else x
}

expect enclosing_interpolated("a", 2.U64) == "a"
expect enclosing_quoted("q", 2.U64) == "q"

enclosing_captured = |x, n| {
	k = |y| enclosing_captured(y, 0) != x
	if (n == 0) x else if (k(x)) enclosing_captured(x, n - 1) else x
}

expect enclosing_captured("a", 2.U64) == "a"

compared_strings = |r, s| {
	a = |p| r.concat(p) == "ab"
	b = |p| r.concat(p) == "ac"
	c = |p| r.concat(p) == "a${p}"
	d = |p| r.concat(p) == "a${s}"
	e = |p| r.concat(p) == "a${p.trim()}"
	f = |p| r.concat(p) == "${s}${p}"
	g = |p| r == "a" and r.concat(p) == "a${p}" and r.concat(p) == "ab"
	[a("b"), b("b"), c("b"), d("b"), e(" b"), e("b"), f("b"), g("b"), g("c")]
}

expect compared_strings("a", "b") == [Bool.True, Bool.False, Bool.True, Bool.True, Bool.False, Bool.True, Bool.False, Bool.True, Bool.False]
expect compared_strings("c", "c") == [Bool.False, Bool.False, Bool.False, Bool.False, Bool.False, Bool.False, Bool.True, Bool.False, Bool.False]

unused_comparisons = |r, s| {
	_a = |p| r.concat(p) == "ab"
	_b = |p| r.concat(p) == "ac"
	_c = |p| r.concat(p) == "a${p}"
	_d = |p| r.concat(p) == "a${s}"
	_e = |p| r.concat(p) == "a${p.trim()}"
	r.concat(s)
}

expect unused_comparisons("a", "b") == "ab"

compared_numbers = |r| {
	a = |p| r.plus(p) == 3
	b = |p| r.plus(p) == 4
	c = |p| r.plus(p) == 3 or r.plus(p) == 4
	[a(1), b(1), c(1), a(2), b(2), c(2)]
}

expect compared_numbers(2.U8) == [Bool.True, Bool.False, Bool.True, Bool.False, Bool.True, Bool.True]
expect compared_numbers(1.5) == [Bool.False, Bool.False, Bool.False, Bool.False, Bool.False, Bool.False]

# A binding inside another can be another name for it, or for a function of its
# recursive group. The two have one type, and one scheme that holds its
# requirements.
own_name = |x, n| {
	k = own_name
	if (n == 0) x == x else k(x, n - 1)
}

expect own_name("a", 2.U64)
expect own_name(7.U8, 2.U64)

own_name_inside = |z| {
	g = |x, n| {
		h = g
		if (n == 0) x == x and z == z else h(x, n - 1)
	}
	(g(z, 1.U8), g("s", 1.U8))
}

expect own_name_inside(3.U8) == (Bool.True, Bool.True)

counted = |n| if (n == 0) "z" else counted_again(n - 1)

counted_again = counted

expect counted_again(3.U8) == "z"
expect counted(2.U64) == "z"

first_of_three = |n, x| if (n == 0) x == x else second_of_three(n - 1, x)

second_of_three = third_of_three

third_of_three = |n, x| if (n == 0) x == x else first_of_three(n - 1, x)

expect first_of_three(3.U8, "s")
expect second_of_three(3.U8, 7.U64)
expect third_of_three(2.U8, [1.U8])
