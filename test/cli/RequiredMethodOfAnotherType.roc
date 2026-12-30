# Inspecting a value describes its type at run time, equality included, even
# where the type has none. `Lacks.same` returns what it is given, a pair, where
# the equality of `Needs` and of `NeedsRow` requires a triple of a type nothing
# else determines, so neither type has an equality at `Lacks`.
Lacks := { n : U64 }.{
	same : Lacks, x -> x
	same = |_, x| x
}

Needs(a) := { item : a }.{
	is_eq : Needs(a), Needs(a) -> Bool where [a.same : a, (Str, Str) -> (c, c, c), c.is_eq : c, c -> Bool]
	is_eq = |l, r| {
		(x, _, _) = l.item.same(("a", "b"))
		(y, _, _) = r.item.same(("a", "b"))
		x == y
	}
}

NeedsRow(a) := { item : a }.{
	is_eq : NeedsRow(a), NeedsRow(a) -> Bool where [a.same : a, { p : (Str, Str) } -> { p : (c, c, c) }, c.is_eq : c, c -> Bool]
	is_eq = |l, r| {
		x = l.item.same({ p: ("a", "b") })
		y = r.item.same({ p: ("a", "b") })
		x.p.0 == y.p.0
	}
}

expect {
	lacks : Needs(Lacks)
	lacks = { item: { n: 1 } }
	Str.inspect(lacks) == "{ item: { n: 1 } }"
}

expect {
	lacks : NeedsRow(Lacks)
	lacks = { item: { n: 1 } }
	Str.inspect(lacks) == "{ item: { n: 1 } }"
}
