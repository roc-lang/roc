# repro for https://github.com/roc-lang/roc/issues/13714
# A local function whose type names only its enclosing function's type
# variable reads a constant whose type is generic. Each use of the local
# function hands the constant's instance on from the enclosing function.
holder = { run: |x| x }

called = |other| {
	inner = |x| [other, (holder.run)(x)]
	inner(other)
}

expect called("a") == ["a", "a"]

passed_as_value = |other| {
	inner = |x| [other, (holder.run)(x)]
	List.map([other, other], inner)
}

expect passed_as_value(7.U8) == [[7, 7], [7, 7]]

also_generic = |other| {
	inner = |x, y| ([other, (holder.run)(x)], y)
	(inner(other, 1.U8), inner(other, "s"))
}

expect also_generic("a") == ((["a", "a"], 1), (["a", "a"], "s"))
