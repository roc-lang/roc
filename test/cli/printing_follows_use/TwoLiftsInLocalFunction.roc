# A local function that prints its own argument and one of the enclosing
# function's prints each as the nominal type its value has there.

TwoLiftsInLocalFunction :: [].{}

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

both = |c, d| {
	f = |x| "${show(x)}, ${show(c)}"
	f(d)
}

expect both(paint, light) == "a light, a paint"

expect both(light, paint) == "a paint, a light"
