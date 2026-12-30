# Two calls of one function give it two nominal types over equal tag unions.
# The function passes the value on inside a type of its own, at a call that is
# checked once for both.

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

code = |c| match c {
	Red => 1.U64
	Blue => 2.U64
}

same_items = |xs| xs.map(|x| x)

in_list = |c| {
	_ = code(c)
	same_items([c])
}

in_nested_list = |c| {
	_ = code(c)
	same_items([[c]])
}

shown = |xs| xs.map(|x| Str.inspect(x))

shown_in_list = |c| {
	_ = code(c)
	shown([c])
}

shown_in_tuples = |c| {
	_ = code(c)
	shown([c].map(|x| (x, [x])))
}

shown_later = |c| {
	_ = code(c)
	|_| shown([c, c])
}

expect (Str.inspect(in_list(paint)), Str.inspect(in_list(light))) == ("[a paint]", "[a light]")

expect (Str.inspect(in_nested_list(paint)), Str.inspect(in_nested_list(light))) == ("[[a paint]]", "[[a light]]")

expect (shown_in_list(paint), shown_in_list(light)) == (["a paint"], ["a light"])

expect (shown_in_tuples(paint), shown_in_tuples(light)) == (["(a paint, [a paint])"], ["(a light, [a light])"])

expect ((shown_later(light))({}), (shown_later(paint))({})) == (["a light", "a light"], ["a paint", "a paint"])
