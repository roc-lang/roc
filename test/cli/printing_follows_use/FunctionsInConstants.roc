import HeldFunctions

FunctionsInConstants :: [].{}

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

same = |c| match c {
	Red => c
	Blue => c
}

compose = |f, g| |x| g(f(x))

# taken out by a pattern
pair = (show, 1.U64)
expect {
	(shown, _) = pair
	(shown(light), shown(Red), shown(lamp)) == ("a light", "Red", "a lamp")
}

(top_shown, top_count) = pair
expect (top_shown(light), top_shown(Blue), top_count) == ("a light", "Blue", 1)

named = { shown: show, count: 2.U64 }
expect {
	{ shown, count } = named
	(shown(light), shown(Red), count) == ("a light", "Red", 2)
}

# a lambda written in the constant
fns = { f: |c| show(c) }
expect ((fns.f)(light), (fns.f)(Red), (fns.f)(lamp)) == ("a light", "Red", "a lamp")

# a lambda that prints its argument itself, for an override with no annotation
Token := [Key(U64), Blank].{
	to_inspect = |_| "hidden"
}

token : Token
token = Key(77)

labels = {
	describe: |t| match t {
		Key(1.U64) => "one"
		Key(_) => Str.inspect(t)
		Blank => "blank"
	},
}
expect ((labels.describe)(token), (labels.describe)(Key(1))) == ("hidden", "one")
expect (labels.describe)(Key(77)) == "Key(77)"

# through other constants
aliased = fns

nested = { inner: fns, other: aliased }
expect ((aliased.f)(light), (aliased.f)(Red)) == ("a light", "Red")
expect ((nested.inner.f)(light), (nested.other.f)(Red)) == ("a light", "Red")
expect ((nested.inner.f)(Red), (nested.other.f)(lamp)) == ("Red", "a lamp")

# computed by a call
composed = compose(same, show)
expect (composed(light), composed(Blue)) == ("a light", "Blue")
composed_pair = (compose(same, show), compose(same, same))
expect ((composed_pair.0)(light), (composed_pair.0)(Red)) == ("a light", "Red")
expect Str.inspect((composed_pair.1)(light)) == "a light"

# inside functions, whose own uses give the type
through = |c| (fns.f)(c)

twice_through = |a, b| "${(fns.f)(a)}/${(fns.f)(b)}"

deeper = |a, b| twice_through(b, a)
expect (through(light), through(Red)) == ("a light", "Red")
expect (twice_through(light, Red), twice_through(Red, lamp)) == ("a light/Red", "Red/a lamp")
expect (deeper(light, Red), deeper(lamp, light)) == ("Red/a light", "a light/a lamp")

destructures = |a, b| {
	(shown, _) = pair
	(shown(a), shown(b))
}
expect (destructures(light, Red), destructures(Blue, lamp)) == (("a light", "Red"), ("Blue", "a lamp"))

local_use = |a, b| {
	inner = |x| "<${(fns.f)(x)}>"
	"${inner(a)}${inner(b)}"
}
expect (local_use(light, Red), local_use(Blue, lamp)) == ("<a light><Red>", "<Blue><a lamp>")

recursive = |c, n| match c {
	Red => if (n == 0.U64) (fns.f)(c) else recursive(c, n - 1)
	Blue => if (n == 0.U64) (fns.f)(c) else recursive(c, n - 1)
}
expect (recursive(light, 3), recursive(Red, 2)) == ("a light", "Red")

# passed on and stored
expect [light, light].map(fns.f) == ["a light", "a light"]
expect [Red, Blue].map(fns.f) == ["Red", "Blue"]
listed = [show, |c| show(c)]
expect listed.map(|f| f(light)) == ["a light", "a light"]
expect listed.map(|f| f(Red)) == ["Red", "Red"]

# two rows in one constant, each lifted by itself
two = { left: |c| show(c), right: |c| "r ${show(c)}" }
expect ((two.left)(light), (two.right)(Red)) == ("a light", "r Red")
expect ((two.left)(Red), (two.right)(lamp)) == ("Red", "r a lamp")

# beside a type variable of the constant
mixed = { f: |c, x| (show(c), x), none: [] }
expect (mixed.f)(light, "s") == ("a light", "s")
expect (mixed.f)(Red, 3.U64) == ("Red", 3)
mixed_through = |c, x| (mixed.f)(c, x)
expect (mixed_through(light, "s"), mixed_through(Red, 3.U64)) == (("a light", "s"), ("Red", 3))

# rows of builtin types
bools = {
	f: |b| match b {
		True => Str.inspect(b)
		False => Str.inspect(b)
	},
}

bool_through = |b| (bools.f)(b)
expect ((bools.f)(1.U64 == 1), bool_through(1.U64 == 2)) == ("True", "False")

tries = {
	f: |r| match r {
		Ok(v) => "ok ${show(v)}"
		Err(_) => "err ${Str.inspect(r)}"
	},
}

ok_light : Try(Light, [Bad])
ok_light = Ok(light)
expect ((tries.f)(ok_light), (tries.f)(Ok(Red))) == ("ok a light", "ok Red")
bad : Try(Light, [Bad])
bad = Err(Bad)
expect ((tries.f)(bad), (tries.f)(Err(2.U8))) == ("err Err(Bad)", "err Err(2)")

# payloads of a row that lifts
Boxed := [Wrap(Light), Bare].{
	to_inspect : Boxed -> Str
	to_inspect = |_| "boxed"
}

boxed : Boxed
boxed = Wrap(light)
expect HeldFunctions.through_wrapping(boxed) == "(a light, boxed)"
expect HeldFunctions.through_wrapping(Wrap(light)) == "(a light, Wrap(a light))"
expect HeldFunctions.through_wrapping(Wrap(3.U8)) == "(3, Wrap(3))"
expect (HeldFunctions.wrapping.wrap)(boxed) == "(a light, boxed)"

# another module's constants
expect ((HeldFunctions.fns.f)(light), (HeldFunctions.fns.f)(Red)) == ("a light", "Red")
expect (HeldFunctions.through(light), HeldFunctions.through(Red)) == ("a light", "Red")
expect (HeldFunctions.each([light]), HeldFunctions.each([Red])) == (["a light"], ["Red"])
expect ((HeldFunctions.labeled("x"))(light), (HeldFunctions.labeled("y"))(Red)) == ("x a light", "y Red")
expect {
	(shown, _) = HeldFunctions.pair
	(shown(light), shown(Blue)) == ("a light", "Blue")
}
imported_through = |c| (HeldFunctions.fns.f)(c)
expect (imported_through(light), imported_through(Red)) == ("a light", "Red")

# a value only a method requirement mentions
Bulb := { on : Bool }.{
	color : Bulb -> Light
	color = |_| light
}

Paint := { wet : Bool }.{
	color : Paint -> [Red, Blue]
	color = |_| Red
}

color_of = |thing| (fns.f)(thing.color())

bulb : Bulb
bulb = { on: True }

paint : Paint
paint = { wet: True }
expect (color_of(bulb), color_of(paint)) == ("a light", "Red")

# in a tuple written where it is taken apart, whose names each have one type
(top_lambda, _) = (|c| show(c), "one")

(top_from_fns, _) = (fns.f, "one")
expect (top_lambda(light), top_from_fns(lamp)) == ("a light", "a lamp")
