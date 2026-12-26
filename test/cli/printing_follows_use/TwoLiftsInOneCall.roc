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

	# Mutually recursive.
	ping = |t, n, c, d| if n == 0 "${show(c)}, ${show(d)}" else t.pong(n - 1, c, d)

	pong = |t, n, c, d| if n == 0 "${show(d)}, ${show(c)}" else t.ping(n - 1, c, d)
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

# A constant computed through such a function.
stored = direct(paint, light)

expect stored == "paint red, light blue"
