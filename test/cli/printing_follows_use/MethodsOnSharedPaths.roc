# Methods that reach the same method by several paths, or call each other, print
# a value that only a method requirement mentions as each use has it (design.md
# "Methods On Open Rows").

MethodsOnSharedPaths :: [].{}

Secret := { id : U64, key : Str }.{
	to_inspect : Secret -> Str
	to_inspect = |_| "<secret>"
}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

show_secret = |s| "${s.id.to_str()} ${Str.inspect(s)}"

show_light = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

# Layers of methods that reach the leaves by several paths.
T := [T].{
	a0 = |t, xs| t.a1(xs).concat(t.b1(xs))
	b0 = |t, xs| t.b1(xs).concat(t.a1(xs))
	a1 = |t, xs| t.leaf(xs).concat(t.other(xs))
	b1 = |t, xs| t.other(xs).concat(t.leaf(xs))
	leaf = |_, xs| xs.map(show_secret)
	other = |_, xs| xs.map(|x| show_secret(x))

	# Methods that call each other.
	p = |t, xs, n| if (n == 0) t.lit(xs) else t.q(xs, n - 1)
	q = |t, xs, n| if (n == 0) t.lit(xs) else t.p(xs, n - 1)
	lit = |_, xs| xs.map(show_light)
	both = |t, xs| t.p(xs, 1.U64).concat(t.q(xs, 2.U64))
}

# The same methods through a local function and an alias of it.
through_alias = |xs| {
	f = |ys| T.T.a0(ys)
	g = f
	g(xs).concat(T.T.b0(xs))
}

secret : Secret
secret = { id: 1, key: "hunter2" }

light : Light
light = Blue

expected = "1 <secret>"

expect T.T.a0([secret]) == [expected, expected, expected, expected]
expect T.T.b0([secret]) == [expected, expected, expected, expected]
expect T.T.a0([{ id: 2.U64, key: "k" }]).first() == Ok("2 { id: 2, key: \"k\" }")
expect through_alias([secret]) == [expected, expected, expected, expected, expected, expected, expected, expected]
expect T.T.both([light]) == ["a light", "a light"]
expect T.T.both([Red, Blue]) == ["Red", "Blue", "Red", "Blue"]
expect {
	x = T.T.a0([secret])
	y = T.T.a0([{ id: 1.U64, key: "hunter2" }])
	x != y and x.len() == y.len()
}
