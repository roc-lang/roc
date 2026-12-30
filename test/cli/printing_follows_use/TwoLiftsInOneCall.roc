# A function that takes two values of equal tag unions, each closed by an
# exhaustive match, can be called with two different nominal types. Each union
# is then the nominal type its own argument has, wherever the function hands
# it on: to another function, to a method, inside a tuple or a list, or to a
# function it returns (design.md "Uncommitted Tag Tails").

TwoLiftsInOneCall :: [].{}

Paint := [Red, Blue].{
	to_inspect : Paint -> Str
	to_inspect = |p| match p {
		Red => "paint red"
		Blue => "paint blue"
	}
}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |l| match l {
		Red => "light red"
		Blue => "light blue"
	}
}

paint : Paint
paint = Red

light : Light
light = Blue

code = |c| match c {
	Red => 1.U64
	Blue => 2.U64
}

show = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

T := [T].{
	one = |_t, c| show(c)

	two = |_t, c, d| "${show(c)}, ${show(d)}"

	codes = |_t, c, d| code(c) * 10 + code(d)

	pair = |_t, p| match p {
		(Red, Blue) => Str.inspect(p)
		(Red, Red) => "both red"
		(Blue, _) => "blue"
	}

	# Recursive, with the two unions in turn where one parameter was.
	step = |t, c| {
		n = code(c)
		|d| if code(d) == 2 {
			n
		} else {
			(t.step(d))(d)
		}
	}

	wrap = |t| |c| t.step(c)

	keep = |_t, c| {
		_ = code(c)
		c
	}

	# Returns a function that captures the union.
	maker = |_t, c| {
		_ = code(c)
		|| show(c)
	}

	# Mutually recursive.
	ping = |t, n, c, d| if (n == 0) "${show(c)}, ${show(d)}" else t.pong(n - 1, c, d)

	pong = |t, n, c, d| if (n == 0) "${show(d)}, ${show(c)}" else t.ping(n - 1, c, d)
}

Named := [Named].{
	label = |_| "named"
}

# A literal's type mentions the type of the value beside it.
Amount(k) := { n : U64, k : List(k) }.{
	from_numeral : Numeral -> Try(Amount(k), [InvalidNumeral(Str)])
	from_numeral = |_| Ok({ n: 5, k: [] })

	with : Amount(k), k -> Str
	with = |amount, k| "${amount.n.to_str()} ${Str.inspect(k)}"
}

with_amount : Amount(k), k -> Str
with_amount = |amount, k| amount.with(k)

# The same, where one of the two types is a type variable of the function that
# holds the literal.
Tally(k, j) := { n : U64, k : List(k), j : List(j) }.{
	from_numeral : Numeral -> Try(Tally(k, j), [InvalidNumeral(Str)])
	from_numeral = |_| Ok({ n: 5, k: [], j: [] })

	with : Tally(k, j), k, j -> Str
	with = |tally, k, j| "${tally.n.to_str()} ${Str.inspect(k)} ${Str.inspect(j)}"
}

with_tally : Tally(k, j), k, j -> Str
with_tally = |tally, k, j| tally.with(k, j)

Holder(a) := [Hold(a)].{
	use : Holder(a), (a -> b) -> b
	use = |h, f| match h {
		Hold(v) => f(v)
	}
}

direct = |c, d| "${show(c)}, ${show(d)}"

through_methods = |c, d| "${T.T.one(c)}, ${T.T.one(d)}"

through_one_method = |t, c, d| t.two(c, d)

both_codes = |t, c, d| t.codes(c, d)

in_tuple = |t, c, d| t.pair((c, d))

in_lists = |c, d| {
	_ = code(c) + code(d)
	(Str.inspect([c]), Str.inspect([d]))
}

returned = |c, d| {
	_ = code(c) + code(d)
	(c, d)
}

recursive = |t, n, c, d| t.ping(n, c, d)

literals = |c, d| {
	_ = code(c) + code(d)
	"${with_amount(5, c)}, ${with_amount(6, d)}"
}

literal_beside_variable = |c, e| {
	_ = code(c)
	with_tally(5, c, e)
}

# Each call looks its method up in the type of the value before the dot, which
# only the caller knows.
lists_mapped = |cs, ds| (cs.map(code), ds.map(code))

both_held = |h, j| h.use(code) * 10 + j.use(code)

in_payloads = |c, d| match (c, d) {
	(Ok(Red), Err(Blue)) => (Str.inspect(c), Str.inspect(d))
	(Ok(_), _) => ("", "")
	(Err(_), Ok(_)) => ("", "")
	(Err(_), Err(_)) => ("", "")
}

with_label = |v, c, d| "${v.label()} ${show(c)}, ${show(d)}"

with_label_twice = |v, c, d| "${with_label(v, c, d)}, ${with_label(v, d, c)}"

kept = |c, d| "${Str.inspect(T.T.keep(c))}, ${Str.inspect(T.T.keep(d))}"

captured = |c, d| "${(T.T.maker(c))()}, ${(T.T.maker(d))()}"

expect direct(paint, light) == "paint red, light blue"

expect direct(light, paint) == "light blue, paint red"

expect direct(paint, paint) == "paint red, paint red"

# One argument is a nominal type and the other stays the plain union.
expect direct(paint, Red) == "paint red, Red"

expect direct(Blue, light) == "Blue, light blue"

expect through_methods(paint, light) == "paint red, light blue"

expect through_methods(Red, light) == "Red, light blue"

expect through_one_method(T.T, paint, light) == "paint red, light blue"

expect through_one_method(T.T, light, paint) == "light blue, paint red"

expect both_codes(T.T, paint, light) == 12

expect in_tuple(T.T, paint, light) == "(paint red, light blue)"

expect in_lists(paint, light) == ("[paint red]", "[light blue]")

expect {
	both : (Paint, Light)
	both = returned(Red, Blue)
	Str.inspect(both) == "(paint red, light blue)"
}

expect recursive(T.T, 0, paint, light) == "paint red, light blue"

expect recursive(T.T, 3, paint, light) == "light blue, paint red"

expect {
	f = T.T.wrap()
	(f(paint))(light) == 1
}

expect literals(paint, light) == "5 paint red, 5 light blue"

expect literals(Red, light) == "5 Red, 5 light blue"

expect literal_beside_variable(light, 1.U64) == "5 light blue 1"

expect lists_mapped([paint], [light]) == ([1], [2])

expect both_held(Holder.Hold(paint), Holder.Hold(light)) == 12

expect {
	good : Try(Paint, Light)
	good = Ok(paint)
	bad : Try(Paint, Light)
	bad = Err(light)
	in_payloads(good, bad) == ("Ok(paint red)", "Err(light blue)")
}

expect with_label_twice(Named.Named, paint, light) == "named paint red, light blue, named light blue, paint red"

expect kept(paint, light) == "paint red, light blue"

expect captured(paint, light) == "paint red, light blue"

# A constant computed through such a function.
stored = direct(paint, light)

expect stored == "paint red, light blue"
