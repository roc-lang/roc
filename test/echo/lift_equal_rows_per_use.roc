# A match over values whose type is inferred closes their rows with a tail that
# is not committed, so each use can lift them into a nominal type with that
# backing (design.md "Uncommitted Tag Tails"). Two such rows can be equal and
# still be lifted into two nominal types, by one call or by two, so nothing may
# treat them as one type. Each nominal type here prints its own name.
First := [Left, Right].{
	to_inspect : First -> Str
	to_inspect = |_| "first"
}

Second := [Left, Right].{
	to_inspect : Second -> Str
	to_inspect = |_| "second"
}

Printer := [Printer].{
	describe : Printer, _x -> Str
	describe = |_, x| "<${Str.inspect(x)}>"

	flip : Printer, x -> x
	flip = |_, x| x
}

# Two parameters with equal rows.
two_rows = |a, b| {
	shown = "${Str.inspect(a)} ${Str.inspect(b)}"
	match a {
		Left => match b {
			Left => "${shown} 1"
			Right => "${shown} 2"
		}
		Right => "${shown} 3"
	}
}

# One row by itself, and an equal one inside a list.
row_and_list = |a, bs| {
	count = |b| match b {
		Left => 1.I64
		Right => 2
	}
	total = bs.fold(0, |acc, b| acc + count(b))
	match a {
		Left => "${Str.inspect(a)} ${Str.inspect(bs)} ${total.to_str()}"
		Right => "${Str.inspect(bs)} ${Str.inspect(a)} ${total.to_str()}"
	}
}

# One method called with each of two equal rows.
two_method_calls = |a, b| {
	printer : Printer
	printer = Printer
	shown = "${printer.describe(a)} ${printer.describe(b)}"
	match a {
		Left => match b {
			Left => "${shown} 1"
			Right => "${shown} 2"
		}
		Right => "${shown} 3"
	}
}

main! = |args| {
	first : First
	first = if (args.len() > 5) Right else Left
	second : Second
	second = if (args.len() > 5) Left else Right
	plain = if (args.len() > 5) Right else Left

	# One local function used at two nominal types and at the plain row.
	show = |a| {
		shown = Str.inspect(a)
		match a {
			Left => "${shown} left"
			Right => "${shown} right"
		}
	}

	# The same, through a method that returns its argument.
	show_flipped = |a| {
		printer : Printer
		printer = Printer
		b = printer.flip(a)
		shown = Str.inspect(b)
		match b {
			Left => "${shown} left"
			Right => "${shown} right"
		}
	}

	echo!(two_rows(first, second))
	echo!("\n")
	echo!(row_and_list(first, [second, second]))
	echo!("\n")
	echo!(two_method_calls(first, second))
	echo!("\n")
	echo!("${show(first)}, ${show(second)}, ${show(plain)}")
	echo!("\n")
	echo!("${show_flipped(first)}, ${show_flipped(second)}, ${show_flipped(plain)}")
	echo!("\n")
	Ok({})
}
