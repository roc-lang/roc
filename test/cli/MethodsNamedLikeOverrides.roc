# A method named `is_eq` or `to_hash` may have any type. Each type here has one
# that does not compare or hash the type, or does so only for some type
# arguments, so nothing may compare or hash a value it does not apply to.
# Inspecting each value describes its type at run time, methods included.

# Too many arguments, and too few.
Extra(a) := { item : a }.{
	is_eq : Extra(a), Extra(a), U64 -> Bool
	is_eq = |_, _, n| n == 3

	to_hash : Extra(a) -> U64
	to_hash = |_| 7
}

# Applies only where the type argument is a pair.
Pairs(a) := { item : a }.{
	is_eq : Pairs((x, y)), Pairs((x, y)) -> Bool
	is_eq = |_, _| Bool.True
}

# Applies only where the type argument is a function of one argument.
Unary(a) := { item : a }.{
	is_eq : Unary((x -> y)), Unary((x -> y)) -> Bool
	is_eq = |_, _| Bool.True
}

# The first argument is another type.
Other := {}.{
	is_eq : Try({}, {}), Other -> Bool
	is_eq = |_, _| Bool.True
}

# The method is a computed value.
make = || |_| Bool.True

Computed(a) := { item : a }.{
	is_eq : Computed(a) -> Bool
	is_eq = make()
}

# The method is local to a function body.
local_type : a -> Str
local_type = |item| {
	Local := { item : a }.{
		is_eq : Local -> Bool
		is_eq = |_| Bool.True
	}
	value : Local
	value = { item: item }
	Str.inspect(value)
}

# `Needs(Lacks)` has no equality, because `Lacks.is_eq` and `Lacks.same` are not
# the methods `Needs.is_eq` requires.
Lacks := { n : U64 }.{
	is_eq : Lacks -> Bool
	is_eq = |_| Bool.True

	same : Lacks -> Bool
	same = |_| Bool.True
}

Needs(a) := { item : a }.{
	is_eq : Needs(a), Needs(a) -> Bool where [a.is_eq : a, a -> Bool, a.same : a, a -> Bool]
	is_eq = |l, r| l.item == r.item and l.item.same(r.item)
}

# `Both.is_eq` requires a method named `is_eq` that takes one argument, which
# `both` hands on from its own caller.
Even := [Even(U64)].{
	is_eq : Even -> Bool
	is_eq = |Even(n)| n % 2 == 0
}

Both(a) := { item : a }.{
	is_eq : Both(a), Both(a) -> Bool where [a.is_eq : a -> Bool]
	is_eq = |l, r| l.item.is_eq() and r.item.is_eq()
}

both : Both(b), Both(b) -> Bool where [b.is_eq : b -> Bool]
both = |x, y| [x] == [y]

even : U64 -> Both(Even)
even = |n| { item: Even(n) }

# One generic function describes `Pairs` at an unknown type argument, the other
# at a triple, and `render` describes both results together.
twice : Pairs(a) -> List(Pairs(a))
twice = |pairs| [pairs, pairs]

twice_triple : Pairs((t, U64, U64)) -> List(Pairs((t, U64, U64)))
twice_triple = |pairs| [pairs, pairs]

render : a, b -> Str
render = |x, y| Str.inspect({ x: [x], y: [y] })

render_both : Pairs(a), Pairs((t, U64, U64)) -> Str
render_both = |x, y| render(twice(x), twice_triple(y))

main! = |_args| {
	extra : Extra(U64)
	extra = { item: 1 }
	echo!("${Str.inspect(extra)} ${Str.inspect(extra.is_eq(extra, 3))} ${Str.inspect(extra.to_hash())}\n")

	triple : Pairs((U64, U64, U64))
	triple = { item: (1, 2, 3) }
	pair : Pairs((U64, U64))
	pair = { item: (1, 2) }
	other_pair : Pairs((U64, U64))
	other_pair = { item: (3, 4) }
	echo!("${Str.inspect(triple)} ${Str.inspect([pair] == [other_pair])}\n")
	echo!("${render_both(triple, triple)}\n")

	binary : Unary((U64, U64 -> U64))
	binary = { item: |a, b| a + b }
	echo!("${Str.inspect(binary)} ${Str.inspect((binary.item)(1, 2))}\n")

	computed : Computed(U64)
	computed = { item: 1 }
	echo!("${Str.inspect(Other.{})} ${Str.inspect(computed)} ${local_type(1.U64)}\n")

	lacks : Needs(Lacks)
	lacks = { item: { n: 1 } }
	echo!("${Str.inspect(lacks)}\n")

	echo!("${Str.inspect(both(even(2), even(4)))} ${Str.inspect(both(even(2), even(3)))}\n")
	Ok({})
}
