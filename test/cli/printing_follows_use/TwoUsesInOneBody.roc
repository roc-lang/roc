import ShownMaker

# Two uses of one function inside one other function each have their own copy
# of the tag union it matches on, so a use that lifts its copy into a nominal
# type leaves the other one alone, under both lowering strategies (design.md
# "Uncommitted Tag Tails").

TwoUsesInOneBody :: [].{}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

Lamp := [Red, Blue].{
	to_inspect : Lamp -> Str
	to_inspect = |_| "a lamp"
}

light : Light
light = Blue

lamp : Lamp
lamp = Red

show = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

both = |p, q| "${show(p)}/${show(q)}"

expect both(light, Red) == "a light/Red"

expect both(Red, light) == "Red/a light"

expect both(light, lamp) == "a light/a lamp"

expect both(light, light) == "a light/a light"

expect both(Red, Blue) == "Red/Blue"

# Through an annotation that names each parameter's type.
both_annotated : Light, [Red, Blue] -> Str
both_annotated = |p, q| both(p, q)

expect both_annotated(light, Red) == "a light/Red"

# Through an alias, and a local function.
both_alias = both

expect (both_alias(light, Red), both_alias(Red, lamp)) == ("a light/Red", "Red/a lamp")

expect {
	inner = |p, q| "${show(p)}/${show(q)}"
	(inner(light, Red), inner(Red, lamp), inner(light, lamp)) == ("a light/Red", "Red/a lamp", "a light/a lamp")
}

# Through a function that captures one of the two.
curried = |p| |q| "${show(p)}/${show(q)}"

expect (curried(light)(Red), curried(Red)(lamp)) == ("a light/Red", "Red/a lamp")

capturing = |p, q| {
	shown_p = |_| show(p)
	shown_q = |_| show(q)
	"${shown_p({})}/${shown_q({})}"
}

expect capturing(light, Red) == "a light/Red"

# In list methods.
lists = |ps, qs| (ps.map(show), qs.map(show))

expect lists([light], [Red]) == (["a light"], ["Red"])

wrapped = |p, q| ([p].map(show), [q].map(show))

expect (wrapped(light, Red), wrapped(Red, lamp)) == ((["a light"], ["Red"]), (["Red"], ["a lamp"]))

joined = |ps, qs| "${Str.join_with(ps.map(show), ",")}/${Str.join_with(qs.map(show), ",")}"

expect (joined([light], [Red]), joined([Red], [lamp])) == ("a light/Red", "Red/a lamp")

nested = |xs| xs.map(|ys| ys.map(show))

expect (nested([[light]]), nested([[Red]])) == ([["a light"]], [["Red"]])

# In records, tuples and tag payloads.
in_record = |r| "${show(r.a)}/${show(r.b)}"

expect (in_record({ a: light, b: Red }), in_record({ a: Red, b: lamp })) == ("a light/Red", "Red/a lamp")

in_tuple = |(m, n)| "${show(m)}/${show(n)}"

expect (in_tuple((light, Red)), in_tuple((Red, lamp))) == ("a light/Red", "Red/a lamp")

full = |f| match f {
	Full(Red) => Str.inspect(f)
	Full(Blue) => Str.inspect(f)
}

in_payload = |p, q| "${full(p)}/${full(q)}"

expect in_payload(Full(light), Full(Red)) == "Full(a light)/Full(Red)"

expect in_payload(Full(Red), Full(lamp)) == "Full(Red)/Full(a lamp)"

# Matched in the function itself rather than by a call.
number = |c| match c {
	Red => 1.U64
	Blue => 2.U64
}

own_matches = |p, q| {
	a = match p {
		Red => 1.U64
		Blue => 2.U64
	}
	b = match q {
		Red => 1.U64
		Blue => 2.U64
	}
	"${(a + b).to_str()} ${Str.inspect((p, q))}"
}

expect own_matches(light, Red) == "3 (a light, Red)"

expect own_matches(Red, lamp) == "2 (Red, a lamp)"

# Returned from the function.
returned = |p, q| {
	_total = number(p) + number(q)
	{ p, q }
}

expect Str.inspect((returned(light, Red), returned(lamp, light))) == "({ p: a light, q: Red }, { p: a lamp, q: a light })"

# A use that lifts leaves an unrelated value of the same tags alone.
expect {
	x : List([Red, Blue])
	x = [Red]
	shown = both(light, Red)
	(shown, Str.inspect(x)) == ("a light/Red", "[Red]")
}

expect {
	x : [Red, Blue]
	x = Red
	(both(x, light), both(light, x), Str.inspect(x)) == ("Red/a light", "a light/Red", "Red")
}

# The same function given to a function that takes one.
apply = |f, v| f(v)

expect (apply(show, light), apply(show, Red)) == ("a light", "Red")

# A list built by a call from values of an outer tag union.
expect {
	args : List([Red, Blue])
	args = [Blue]
	x = args.map(|_| Red)
	(ShownMaker.lights([light]), ShownMaker.lights(x)) == (["a light"], ["Red"])
}

# The same through functions of another module.
imported_both = |ps, qs| (ShownMaker.lights(ps), ShownMaker.lights(qs))

expect imported_both([light], [Red]) == (["a light"], ["Red"])
