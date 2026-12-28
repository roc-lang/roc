# Derived `is_eq : _` and `to_hash : _` of generic nominals instantiated with
# a function-body type with its own `is_eq` and `to_hash`, and a derived
# `is_eq : _` on types declared in the function body itself, both compared with
# `==` and called by name, from the body, a closure, and a sibling method.

Pair(a) := { left : a, right : a }.{
	is_eq : _
	to_hash : _
}

Tagged(a) := [One(a), Two(a, a)].{
	is_eq : _
}

count_distinct = |items| Set.from_list(items).len()

has_item = |items, item| items.contains(item)

slack = 1

main! = |_args| {
	Approx := { n : U64 }.{
		is_eq = |a, b| a.n / (slack * 4) == b.n / (slack * 4)
		to_hash = |m, hasher| hasher.write_u64(m.n / (slack * 4))
	}

	Box2(x) := { item : x }.{
		is_eq : _
	}

	Plain := { v : U64, tag : Str }.{
		same = |x, y| Plain.is_eq(x, y)
		is_eq : _
	}

	a = Approx.{ n: 1 }
	b = Approx.{ n: 2 }
	far = Approx.{ n: 9 }
	pairs = [Pair.{ left: a, right: Approx.{ n: 5 } }, Pair.{ left: b, right: Approx.{ n: 6 } }]
	distinct = count_distinct(pairs)
	found = has_item(pairs, Pair.{ left: Approx.{ n: 3 }, right: Approx.{ n: 7 } })
	boxed = Box2.{ item: a } == Box2.{ item: b }
	boxed_pair = Box2.{ item: Pair.{ left: a, right: a } } == Box2.{ item: Pair.{ left: far, right: a } }
	tagged = Tagged.One(a) == Tagged.One(b)
	tagged_shape = Tagged.Two(a, b) == Tagged.One(b)
	plain = Plain.{ v: 1, tag: "x" } == Plain.{ v: 1, tag: "y" }
	in_closure = (|| Pair.{ left: a, right: b } == Pair.{ left: far, right: b })()
	first = Plain.{ v: 1, tag: "x" }
	named = Plain.is_eq(first, Plain.{ v: 1, tag: "x" })
	matches_first = |other| Plain.is_eq(first, other)
	named_in_closure = [Plain.{ v: 2, tag: "x" }, first].map(matches_first)
	named_in_method = Plain.same(first, Plain.{ v: 1, tag: "y" })
	echo!("${Str.inspect(named)} ${Str.inspect(named_in_closure)} ${Str.inspect(named_in_method)} ")
	echo!("${Str.inspect(distinct)} ${Str.inspect(found)} ${Str.inspect(boxed)} ${Str.inspect(boxed_pair)} ${Str.inspect(tagged)} ${Str.inspect(tagged_shape)} ${Str.inspect(plain)} ${Str.inspect(in_closure)}\n")
	Ok({})
}
