## A function's result can hold a row its annotation bounds inside a row that
## stays open. The function builds the inner tag by its own tags, and each use
## that allows more tags there converts the value it gets.
BoxySealedRowInRowNode := [].{}

import BoxySealedRowInRowNodeDep

Named := [One([Red, Blue, Green]), Two]

wrap = |n| {
	color : [Red, Blue]
	color = if n == 1.U64 { Red } else { Blue }
	One(color)
}

wide : U64 -> [One([Red, Blue, Green])]
wide = |n| wrap(n)

expect Str.inspect(wide(1)) == "One(Red)"
expect Str.inspect(wide(2)) == "One(Blue)"

## The use makes the open row a nominal type that lists more tags.
named : U64 -> Named
named = |n| wrap(n)

expect Str.inspect(named(1)) == "One(Red)"

## The function as a value, and as another function's argument.
expect {
	f : U64 -> [One([Red, Blue, Green]), Two]
	f = wrap
	f(1) == One(Red)
}
expect {
	all : List([One([Red, Blue, Green])])
	all = List.map([1, 2], wrap)
	Str.inspect(all) == "[One(Red), One(Blue)]"
}

## Rows below other rows.
deep = |n| {
	color : [Red, Blue]
	color = if n == 1.U64 { Red } else { Blue }
	if n == 7 { Zed(color, "x") } else { One(Mid(n, Two(color))) }
}

deep_wide : U64 -> [One([Alpha, Mid(U64, [Two([Red, Blue, Green]), Three])]), Zed([Red, Blue, Green], Str)]
deep_wide = |n| deep(n)

expect Str.inspect(deep_wide(1)) == "One(Mid(1, Two(Red)))"
expect Str.inspect(deep_wide(7)) == "Zed(Blue, \"x\")"

## The bounded row holds a value of the caller's type.
generic : U64, a -> [One([Red(a), Blue]), ..others]
generic = |n, a| if n == 1 { One(Red(a)) } else { One(Blue) }

generic_wide : U64 -> [One([Red(Str), Blue, Green, Aqua]), Two]
generic_wide = |n| generic(n, "s")

expect Str.inspect(generic_wide(1)) == "One(Red(\"s\"))"
expect Str.inspect(generic_wide(2)) == "One(Blue)"

## A caller that leaves the wider row open itself.
between = |n, x| if n == 5 { One(Green(x)) } else { wrap(n) }

between_wide : U64 -> [One([Red, Blue, Green(Str), Aqua]), Two]
between_wide = |n| between(n, "hi")

expect Str.inspect(between_wide(1)) == "One(Red)"
expect Str.inspect(between_wide(5)) == "One(Green(\"hi\"))"
expect Str.inspect(between(1, 1.U8)) == "One(Red)"

## An outer row a match closed, which a use can still make a nominal type.
matched = |n| {
	color : [Red, Blue]
	color = if n == 1.U64 { Red } else { Blue }
	made = if n < 5 { One(color) } else { Two }
	match made {
		One(_) => made
		Two => made
	}
}

matched_named : U64 -> Named
matched_named = |n| matched(n)

matched_wide : U64 -> [One([Red, Blue, Green]), Two]
matched_wide = |n| matched(n)

expect Str.inspect(matched_named(1)) == "One(Red)"
expect Str.inspect(matched_wide(1)) == "One(Red)"

## The error of a `Try`, returned early into a wider error.
check = |n| {
	color : [Red, Blue]
	color = if n == 1.U64 { Red } else { Blue }
	if n == 9 { Ok(n) } else { Err(Bad(color)) }
}

run : U64 -> Try(U64, [Bad([Red, Blue, Green]), Worse(Str)])
run = |n| {
	x = check(n)?
	Ok(x + 1)
}

expect run(1) == Err(Bad(Red))
expect run(9) == Ok(10)

## A function declared inside another one.
local : U64 -> ([One([Red, Blue, Green])], [One([Red, Blue, Aqua]), Two])
local = |n| {
	inner = |m| {
		color : [Red, Blue]
		color = if m == 1.U64 { Red } else { Blue }
		One(color)
	}
	(inner(n), inner(n))
}

expect Str.inspect(local(1)) == "(One(Red), One(Red))"

## A function another module defines.
imported : U64 -> [Shade([Red, Blue, Green]), Tint]
imported = |n| BoxySealedRowInRowNodeDep.shade(n)

expect Str.inspect(imported(1)) == "Shade(Red)"
