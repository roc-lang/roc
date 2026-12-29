# Generic functions holding a string literal whose type names the type of a
# tag union an exhaustive match closed (design.md "Literal Arguments").

LiteralLabels :: [].{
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

}
