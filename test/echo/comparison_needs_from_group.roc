# Derived comparisons of types whose own `is_eq` or `to_hash` calls back into
# the recursive group that compares them. Such a method shares what the group
# requires, which its type does not say, so inside the group its `7` has the
# type the group is called at, and outside the group it has its default type.

show = |n, v| {
	if (n == 0)
		Json.to_str({ v: v })
	else if ({ a: Foo.L(1), b: n } == { a: Foo.L(2), b: n })
		"same ${Json.to_str({ v: v })}"
	else
		"differs"
}

Foo := [L(U8)].{
	is_eq = |Foo.L(_), Foo.L(_)| show(0, 7) == "{\"v\":7.0}"
	to_hash = |Foo.L(_), hasher| show(0, 7).to_hash(hasher)
}

# The same comparison at the type the group is called at
Never := [L(U8)].{
	is_eq = |Never.L(_), Never.L(_)| tell(0, 7) == "{\"v\":7}"
}

tell = |n, v| if (n == 0) Json.to_str({ v: v }) else if ((Never.L(1), 1.U8) == (Never.L(1), 1.U8)) "same" else "differs"

# Compared only from outside its group
Outer := [L(U8)].{
	is_eq = |Outer.L(_), Outer.L(_)| say(0, 7) == "{\"v\":7.0}"
}

say = |n, v| if (n == 0) Json.to_str({ v: v }) else if (Outer.L(1) == Outer.L(2)) "same" else "differs"

local = |n, v| {
	Local := [L(U8)].{
		is_eq = |Local.L(_), Local.L(_)| local(0, 7) == "{\"v\":7.0}"
	}
	if (n == 0) Json.to_str({ v: v }) else if ({ a: Local.L(1), b: n } == { a: Local.L(2), b: n }) "same" else "differs"
}

main! = |_| {
	echo!("${show(0, 3.U8)} ${show(1, 3.U8)}\n")
	echo!("${tell(1, 3.U8)}\n")
	echo!("${say(1, 3.U8)} ${Str.inspect({ a: Outer.L(1), b: 1.U8 } == { a: Outer.L(2), b: 1 })} ${Str.inspect([Outer.L(1)] == [Outer.L(2)])}\n")
	echo!("${local(1, 3.U8)}\n")
	keys = Set.from_list([{ k: Foo.L(1) }, { k: Foo.L(2) }])
	echo!("${keys.len().to_str()}\n")
	Ok({})
}
