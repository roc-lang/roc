# A generic function passes a tag union to functions that are not generic, and
# reads it back from them. Each use of the generic function makes that union a
# nominal type of its own, on both sides of every such call.

TwoLiftsThroughClosedCalls :: [].{}

Paint := [Red, Blue].{
	to_inspect = |_| "a paint"
}

Light := [Red, Blue].{
	to_inspect = |_| "a light"
}

paint : Paint
paint = Red

light : Light
light = Red

swap = |c| match c {
	Red => Blue
	Blue => Red
}

keep = |c| match c {
	Red => c
	Blue => c
}

code = |c| match c {
	Red => 1.U64
	Blue => 2.U64
}

beside = |c, other| {
	kept = keep(c)
	(Str.inspect(kept), code(kept), Str.inspect(swap(c)), other.to_str())
}

through = |c, other| beside(keep(c), other)

both = |c, d, other| (through(c, other), beside(d, other))

expect beside(paint, 1.U8) == ("a paint", 1, "Blue", "1")

expect beside(light, 2.U16) == ("a light", 1, "Blue", "2")

expect both(paint, light, 3.U8) == (("a paint", 1, "Blue", "3"), ("a light", 1, "Blue", "3"))

expect both(light, paint, 4.U16) == (("a light", 1, "Blue", "4"), ("a paint", 1, "Blue", "4"))

expect through(Red, 5.U8) == ("Red", 1, "Blue", "5")
