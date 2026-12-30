LocalFunctions :: [].{}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

light : Light
light = Blue

Lamp := [Red, Blue].{
	to_inspect : Lamp -> Str
	to_inspect = |_| "a lamp"
}

lamp : Lamp
lamp = Red

show = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

apply = |f, x| f(x)

# a named local function, called
called = |{}| {
	local = |c| match c {
		Red => Str.inspect(c)
		Blue => Str.inspect(c)
	}
	(local(light), local(Red), local(lamp))
}
expect called({}) == ("a light", "Red", "a lamp")

# with a captured value
capturing = |prefix| {
	local = |c| Str.concat(prefix, show(c))
	(local(light), local(Red), local(lamp))
}
expect capturing("> ") == ("> a light", "> Red", "> a lamp")

# passed as a value
passed = |{}| {
	local = |c| show(c)
	(apply(local, light), apply(local, Red), apply(local, lamp), [light, Red].map(local))
}
expect passed({}) == ("a light", "Red", "a lamp", ["a light", "a light"])

# passed as a value, with a captured value
passed_capturing = |prefix| {
	local = |c| Str.concat(prefix, show(c))
	(apply(local, light), apply(local, Red), local(lamp))
}
expect passed_capturing("> ") == ("> a light", "> Red", "> a lamp")

# through a local alias
aliased = |{}| {
	alias = show
	again = alias
	(alias(light), again(Red), apply(again, lamp))
}
expect aliased({}) == ("a light", "Red", "a lamp")

# declared in another local function
nested = |prefix| {
	outer = |c| {
		inner = |d| Str.concat(prefix, show(d))
		(inner(c), inner(lamp), show(c))
	}
	(outer(light), outer(Red))
}
expect nested("> ") == (("> a light", "> a lamp", "a light"), ("> Red", "> a lamp", "Red"))

# whose parameter is a value of the function around it
shared = |a| {
	local = |c| [c, a].map(show)
	(local(a), show(a))
}
expect (shared(light), shared(Red)) == ((["a light", "a light"], "a light"), (["Red", "Red"], "Red"))

# recursive
repeated = |{}| {
	local = |c, n| if (n == 0) show(c) else local(c, n - 1)
	(local(light, 2.U64), local(Red, 2.U64), local(lamp, 1.U64))
}
expect repeated({}) == ("a light", "Red", "a lamp")

# with a variable beside the tag union
tried = |{}| {
	local = |r| match r {
		Ok(_) => Str.inspect(r)
		Err(_) => "an error"
	}
	(local(Ok(light)), local(Ok(1.U64)), local(Ok("one")))
}
expect tried({}) == ("Ok(a light)", "Ok(1)", "Ok(\"one\")")

# whose values only a method call mentions
mapped = |{}| {
	local = |cs| cs.map(show)
	(local([light]), local([Red, Blue]), local([lamp]))
}
expect mapped({}) == (["a light"], ["Red", "Blue"], ["a lamp"])

mapped_as_value = |{}| {
	local = |cs| cs.map(show)
	(apply(local, [light]), apply(local, [Red, Blue]))
}
expect mapped_as_value({}) == (["a light"], ["Red", "Blue"])

# a lambda stored in what a function returns
make = |_| { f: |c| show(c) }
expect ((make({}).f)(light), (make({}).f)(Red), (make({}).f)(lamp)) == ("a light", "Red", "a lamp")

make_capturing = |prefix| { f: |c| Str.concat(prefix, show(c)), g: [|c| show(c)] }
expect ((make_capturing("> ").f)(light), (make_capturing("> ").f)(Red)) == ("> a light", "> Red")
expect make_capturing("> ").g.map(|g| g(light)) == ["a light"]
expect make_capturing("> ").g.map(|g| g(Red)) == ["Red"]

make_mapped = |_| { f: |cs| cs.map(show) }
expect ((make_mapped({}).f)([light]), (make_mapped({}).f)([Red])) == (["a light"], ["Red"])

# a lambda stored in a value of the body
stored = |{}| {
	fns = { f: |c| show(c) }
	(shown, _) = (|c| show(c), 1.U64)
	((fns.f)(light), shown(light))
}
expect stored({}) == ("a light", "a light")

# returned
returned = |_| |c| show(c)
expect (returned({})(light), returned({})(Red), returned({})(lamp)) == ("a light", "Red", "a lamp")

# returning its own parameter
kept = |{}| {
	local = |c| match c {
		Red => c
		Blue => c
	}
	(Str.inspect(local(light)), Str.inspect(local(Red)), show(local(lamp)))
}
expect kept({}) == ("a light", "Red", "a lamp")

# given a Bool
flagged = |{}| {
	local = |b| match b {
		True => Str.inspect(b)
		False => Str.inspect(b)
	}
	(local(1.U64 == 1.U64), local(False), apply(local, 1.U64 == 2.U64))
}
expect flagged({}) == ("True", "False", "False")

# a local value of the parameter's type
beside = |c| {
	fixed = Blue
	both = [fixed, c]
	shown = Str.inspect(fixed)
	match c {
		Red => (shown, both.len())
		Blue => (shown, both.len())
	}
}
expect (beside(light), beside(Red)) == (("a light", 2), ("Blue", 2))

# a local function taken out of a constant tuple
chosen = |c| {
	(f, _) = (|d| show(d), 1.U64)
	f(c)
}
expect (chosen(light), chosen(Red)) == ("a light", "Red")
