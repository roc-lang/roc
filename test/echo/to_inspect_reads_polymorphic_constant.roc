# `to_inspect` methods of generic types that read polymorphic constants at the
# type's own arguments, which only the inspected values fix

empty = []

pairs = empty.map(|x| (x, x))

all = |items| items.concat(empty)

Unannotated(a) := { items : List(a), n : U8 }.{
	to_inspect = |g| "U(${g.items.concat(empty).len().to_str()} ${(g.n + 1).to_str()})"
}

Annotated(a) := { items : List(a) }.{
	to_inspect : Annotated(a) -> Str
	to_inspect = |g| "A(${all(g.items).len().to_str()} ${pairs.concat(g.items.map(|x| (x, x))).len().to_str()})"
}

# An ordinary call reads the instance its own edge names
Called(a) := { items : List(a) }.{
	to_inspect = |g| "C(${g.items.concat(empty).len().to_str()})"
}

show = |x| Str.inspect({ items: [x] })

# Inspected in generic code at types only its callers fix
nested : a -> Str
nested = |x| Str.inspect([Annotated.({ items: [x, x] })])

deeper : a -> Str
deeper = |x| nested(Unannotated.({ items: [x], n: 1 }))

main! = |_| {
	u : Unannotated(Str)
	u = { items: ["s"], n: 4 }
	v : Unannotated(U8)
	v = { items: [1, 2], n: 5 }
	a : Annotated(Str)
	a = { items: ["q"] }
	c : Called(I64)
	c = { items: [1, 2, 3] }
	echo!("${Str.inspect(u)} ${Str.inspect([v])} ${show(a)}\n")
	echo!("${c.to_inspect()} ${Str.inspect(c)} ${show(c)} ${show(v)}\n")
	echo!("${nested("s")} ${nested(1.U8)} ${deeper("q")} ${deeper({ a: 1.U8 })}\n")
	Ok({})
}
