# Functions read constants at the nominal types their callers give to equal tag
# unions, which only a match has closed

Paint := [Red, Blue].{
	to_inspect = |_| "a paint"
}

Light := [Red, Blue].{
	to_inspect = |_| "a light"
}

code = |c| match c {
	Red => 1.U8
	Blue => 2.U8
}

paint : Paint
paint = Red

light : Light
light = Blue

none = { items: [], keep: |x| x }

# The constant's type keeps a variable, which each read gives a union
held = |c| {
	_ = code(c)
	Str.inspect((none.keep)(c))
}
expect (held(paint), held(light)) == ("a paint", "a light")

listed = |c, d| {
	_ = code(c)
	_ = code(d)
	(Str.inspect(none.items.append(c)), Str.inspect(none.items.append(d)))
}
expect listed(paint, light) == ("[a paint]", "[a light]")
expect listed(light, paint) == ("[a light]", "[a paint]")

# The constant holds the functions that close the unions
reader = {
	read: code,
	show: |c| {
		_ = code(c)
		Str.inspect(c)
	},
}

both = |c, d| ((reader.read)(c), (reader.show)(c), (reader.show)(d))
expect both(paint, light) == (1, "a paint", "a light")
expect both(light, paint) == (2, "a light", "a paint")
