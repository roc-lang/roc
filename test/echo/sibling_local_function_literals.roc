# A number literal in a local function converts at the type the function
# declaring it fixes, whichever sibling the literal is reached through.
app [main!] {}

is_zero = |n| n == 0

# `next`'s literal has the type of `count`, which belongs to `through_sibling`.
through_sibling = |value, other, count| {
	next = |inner| if (count == 0) inner else other
	again = |inner| next(inner)
	again(value)
}

# The literal is in a top-level function reached through a local alias.
through_alias = |value, other, count| {
	zero = is_zero
	next = |inner| if (zero(count)) inner else other
	again = |inner| next(inner)
	again(value)
}

# `again` has a number type of its own, too narrow for `next`'s literal.
through_other_number = |value, other, count| {
	next = |inner| if (count == 300) other else inner
	again = |inner, n| if (n == 1) next(inner) else other
	again(value, 1.I8)
}

# The siblings are declared one scope inside the function whose parameter has
# the literals' type.
through_nested = |value, other, count| {
	middle = |fallback| {
		next = |inner| if (count == 0) inner else fallback
		again = |inner| next(inner)
		last = |inner| if (count == 1) fallback else again(inner)
		last(value)
	}
	outer = |inner| middle(inner)
	outer(other)
}

main! = |args| {
	zero = args.len()
	echo!("${through_sibling("a", "b", zero)}${through_sibling("a", "b", 1.U8)}\n")
	echo!("${through_alias("a", "b", zero)}${through_alias("a", "b", 1.5)}\n")
	echo!("${through_other_number("a", "b", zero)}${through_other_number("a", "b", 300.I16)}\n")
	echo!("${through_nested("a", "b", zero)}${through_nested("a", "b", 1.I128)}${through_nested("a", "b", 2.U16)}\n")
	Ok({})
}
