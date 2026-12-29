import LiteralLabels

# A literal in a generic function is converted at the type each use gives it,
# also where that type names a tag union an exhaustive match closed, which
# each use has as the nominal type it makes it or as the plain tag union
# (design.md "Literal Arguments").

LiteralsFollowUse :: [].{}

# Holds a function, so its conversion runs where the literal is used.
Printer(ctx) :: { text : Str, show : ctx -> Str }.{
	from_quote : Str -> Try(Printer(ctx), [BadQuotedBytes(Str)])
	from_quote = |raw| Ok({ text: raw, show: |c| Str.inspect(c) })

	print : Printer(ctx), ctx -> Str
	print = |printer, c| Str.concat(printer.text, (printer.show)(c))
}

Light := [Red, Green].{
	to_inspect : Light -> Str
	to_inspect = |_| "a light"
}

# The literal's type mentions only this function's variable.
labeled : a -> Str
labeled = |a| {
	printer : Printer(a)
	printer = "it is "
	printer.print(a)
}

# An exhaustive match closes the tag union, which each use can still lift.
describe = |c| {
	_ = match c {
		Red => 1
		Green => 2
	}
	labeled(c)
}

light : Light
light = Red

describe2 = describe

table = {
	f: |c| {
		_ = match c {
			Red => 1
			Green => 2
		}
		labeled(c)
	},
}

pick = |flag| if (flag) describe else (|c| describe2(c))

picked = pick(Bool.True)

(pair_f, pair_n) = (describe, 1.U8)

use_table = |c| (table.f)(c)

use_picked = |c| picked(c)

# Two unions of one shape, each lifted on its own.
two = |a, b| {
	_ = match a {
		Red => 1
		Green => 2
	}
	_ = match b {
		Red => 1
		Green => 2
	}
	Str.concat(labeled(a), labeled(b))
}

Lamp := [Red, Green].{
	to_inspect : Lamp -> Str
	to_inspect = |_| "a lamp"
}

lamp : Lamp
lamp = Green

local = |prefix| {
	go = |c| {
		_ = match c {
			Red => 1
			Green => 2
		}
		printer : Printer(_)
		printer = "it is "
		Str.concat(prefix, printer.print(c))
	}
	(go(light), go(Green), go(lamp))
}

Shade := [Red, Green].{
	to_inspect : Shade -> Str
	to_inspect = |_| "a shade"
}

shade : Shade
shade = Green

open_use = |c| LiteralLabels.use_table(c)

expect describe(light) == "it is a light"

expect describe2(light) == "it is a light"

expect describe2(Green) == "it is Green"

expect (table.f)(light) == "it is a light"

expect (table.f)(Green) == "it is Green"

expect picked(light) == "it is a light"

expect picked(Green) == "it is Green"

expect use_table(light) == "it is a light"

expect use_table(Green) == "it is Green"

expect use_picked(lamp) == "it is a lamp"

expect (pair_f(light), pair_n) == ("it is a light", 1)

expect two(light, lamp) == "it is a lightit is a lamp"

expect two(light, Green) == "it is a lightit is Green"

expect two(Red, lamp) == "it is Redit is a lamp"

expect local("> ") == ("> it is a light", "> it is Green", "> it is a lamp")

expect List.map([light], describe2) == ["it is a light"]

expect LiteralLabels.describe(shade) == "it is a shade"

expect LiteralLabels.describe(LiteralLabels.light) == "it is a light"

expect LiteralLabels.describe(Green) == "it is Green"

expect LiteralLabels.describe2(shade) == "it is a shade"

expect (LiteralLabels.table.f)(shade) == "it is a shade"

expect (LiteralLabels.table.f)(Green) == "it is Green"

expect LiteralLabels.picked(shade) == "it is a shade"

expect LiteralLabels.use_picked(shade) == "it is a shade"

expect LiteralLabels.two(shade, LiteralLabels.light) == "it is a shadeit is a light"

expect open_use(shade) == "it is a shade"

expect open_use(Green) == "it is Green"
