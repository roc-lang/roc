# A function calls a method on each of two values whose types only its caller
# knows, passing the same tag union function to both. Each union is then the
# nominal type its own method takes.

TwoLiftsInRequirements :: [].{}

Paint := [Red, Blue].{
	to_inspect : Paint -> Str
	to_inspect = |_| "a paint"
}

Light := [Red, Blue].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

paint : Paint
paint = Red

light : Light
light = Red

show = |c| match c {
	Red => Str.inspect(c)
	Blue => Str.inspect(c)
}

Holder(a) := [Hold(a)].{
	use : Holder(a), (a -> b) -> b
	use = |h, f| match h {
		Hold(v) => f(v)
	}
}

lists = |cs, ds| (cs.map(show), ds.map(show))

held = |h, j| (h.use(show), j.use(show))

in_turn = |cs, ds| {
	first = cs.map(show)
	second = ds.map(show)
	first.concat(second)
}

expect lists([paint], [light]) == (["a paint"], ["a light"])

expect lists([light], [paint]) == (["a light"], ["a paint"])

# One argument stays the plain union.
expect lists([paint], [Red]) == (["a paint"], ["Red"])

expect held(Holder.Hold(paint), Holder.Hold(light)) == ("a paint", "a light")

expect in_turn([paint], [light]) == ["a paint", "a light"]
