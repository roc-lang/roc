# An unannotated `to_inspect` on a generic type may call unannotated methods
# that call themselves or each other. Inspection uses it at every type the
# owner is applied to, so nothing about the owner's type arguments is left to
# infer when the module finishes checking.

# A method that calls itself.
Repeat(a) := [Repeat(a, Str)].{
	mark = |Repeat.Repeat(_, text)| text

	times = |r, n| if (n == 0) "" else "${r.mark()}${r.times(n - 1)}"

	to_inspect = |r| "Repeat(${r.times(3)})"
}

# Two methods that call each other.
Turns(a) := [Turns(a)].{
	ping = |t, n| if (n == 0) "." else "ping ${t.pong(n - 1)}"

	pong = |t, n| if (n == 0) "." else "pong ${t.ping(n - 1)}"

	to_inspect = |t| t.ping(3)
}

# A recursive call passing on a list whose element type nothing decides.
Undecided(a) := [Undecided(a)].{
	count = |u, items, n| if (n == 0) "end ${items.len().to_str()}" else "x${u.count(items, n - 1)}"

	to_inspect = |u| u.count([], 2)
}

# Two type arguments, and a recursive method through an annotated one.
Both(a, b) := [Both(a, b)].{
	down = |p, n| if (n == 0) "both" else p.step(n)

	step : Both(a, b), U64 -> Str
	step = |p, n| p.down(n - 1)

	to_inspect = |p| p.down(2)
}

# Declared and never inspected.
Unused(a) := [Unused(a)].{
	loop = |u, n| if (n == 0) "" else u.loop(n - 1)

	to_inspect = |u| u.loop(1)
}

show = |x| Str.inspect(x)

main! = |_args| {
	echo!("${Str.inspect(Repeat.Repeat(1.U8, "ab"))}\n")
	echo!("${Str.inspect([Repeat.Repeat("s", "c")])}\n")
	echo!("${show({ left: Repeat.Repeat([1.U8], "d"), right: Turns.Turns("t") })}\n")
	echo!("${Repeat.Repeat(1.U8, "e").to_inspect()}\n")
	echo!("${Str.inspect(Undecided.Undecided("u"))}\n")
	echo!("${Str.inspect(Both.Both(1.U8, "b"))}\n")
	echo!("${show(Both.Both("b", Turns.Turns(2.U8)))}\n")
	Ok({})
}
