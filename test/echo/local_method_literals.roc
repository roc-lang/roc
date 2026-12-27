## A method of a type declared in a function body converts its literals at the
## types each call gives it, which can be types of the enclosing function.

# The literal has the enclosing function's type.
bumped : a, U64 -> a where [a.from_numeral : Numeral -> Try(a, [InvalidNumeral(Str)]), a.plus : a, a -> a]
bumped = |x, n| {
	Local := [L].{
		bump : Local, a, U64 -> a
		bump = |_local, y, k| if (k == 0) y + 5 else y
	}
	Local.L.bump(x, n)
}

# The literal has a type of the method's own, which each call fixes.
added = |n, a| {
	Local := [L].{
		add = |_local, k| k + 1
	}
	(Local.L.add(n), Local.L.add(a), Local.L.add(5.U16))
}

# The method passes a literal back to the enclosing function.
again = |n, a| {
	Local := [L].{
		back = |_local, k, z| (again(k, 4), z)
	}
	if (n == 0) Str.inspect(a) else {
		(first, second) = Local.L.back(n - 1, "z")
		"${first} ${second}"
	}
}

main! = |_| {
	echo!("${Str.inspect(bumped(3.U8, 0))} ${Str.inspect(bumped(3.5.Dec, 0))} ${Str.inspect(bumped(3.U8, 1))}\n")
	echo!("${Str.inspect(added(1.U64, 4.U8))}\n")
	echo!("${Str.inspect(added(1.5.Dec, 4.I8))}\n")
	echo!("${again(1.U64, 3.U8)} ${again(0.U8, 3.U8)}\n")
	Ok({})
}
