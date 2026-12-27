# An annotation can state a requirement about two record types that end in one
# row variable, and the body can then make them one type, as passing both to
# `List.contains` does. Both statements are then about that type, and each
# method call in the body is answered by one of them.

TwoRowRecordsMadeOne :: [].{}

Num := { id : U64, b : U64 }.{
	is_eq : Num, Num -> Bool
	is_eq = |x, y| x.id == y.id

	to_hash : Num, Hasher -> Hasher
	to_hash = |x, hasher| x.id.to_hash(hasher)

	foo : Num, Num -> U64
	foo = |x, y| x.id * 10 + y.id
}

has : List({ id : U64, ..r }), { id : U64, ..r } -> Bool where [r.is_eq : r, r -> Bool]
has = |items, item| items.contains(item)

has_forward : List({ id : U64, ..r }), { id : U64, ..r } -> Bool where [r.is_eq : r, r -> Bool]
has_forward = |items, item| has(items, item)

has_forward_inferred = |items, item| has(items, item)

distinct : List({ id : U64, ..r }) -> Set({ id : U64, ..r }) where [r.is_eq : r, r -> Bool, r.to_hash : r, Hasher -> Hasher]
distinct = |items| Set.from_list(items)

equal : { id : U64, ..r }, { id : U64, ..r } -> Bool where [r.is_eq : r, r -> Bool]
equal = |x, y| x == y

# The calls are each answered before the list makes the two records one type.
foo_then_list : { id : U64, ..r }, { id : U64, ..r } -> (U64, U64, U64) where [r.foo : r, r -> U64]
foo_then_list = |x, y| {
	from_x = x.foo(x)
	from_y = y.foo(y)
	(from_x, from_y, [x, y].len())
}

list_then_foo : { id : U64, ..r }, { id : U64, ..r } -> (U64, U64, U64) where [r.foo : r, r -> U64]
list_then_foo = |x, y| {
	len = [x, y].len()
	(x.foo(y), y.foo(x), len)
}

expect has([{ id: 1, b: 2 }], { id: 1, b: 2 }) == True
expect has([{ id: 1, b: 2 }], { id: 1, b: 3 }) == False
expect has([Num.{ id: 1, b: 2 }], Num.{ id: 1, b: 3 }) == True
expect has_forward([Num.{ id: 1, b: 2 }], Num.{ id: 1, b: 3 }) == True
expect has_forward([{ id: 1, b: 2 }], { id: 1, b: 3 }) == False
expect has_forward_inferred([Num.{ id: 1, b: 2 }], Num.{ id: 1, b: 3 }) == True
expect has_forward_inferred([{ id: 1, b: 2 }], { id: 1, b: 3 }) == False
expect distinct([{ id: 1, b: 2 }, { id: 1, b: 2 }, { id: 1, b: 3 }]).len() == 2
expect distinct([Num.{ id: 1, b: 2 }, Num.{ id: 1, b: 2 }, Num.{ id: 1, b: 3 }]).len() == 1
expect equal(Num.{ id: 1, b: 2 }, Num.{ id: 1, b: 3 }) == True
expect equal({ id: 1, b: 2 }, { id: 1, b: 3 }) == False
expect foo_then_list(Num.{ id: 1, b: 0 }, Num.{ id: 2, b: 0 }) == (11, 22, 2)
expect list_then_foo(Num.{ id: 1, b: 0 }, Num.{ id: 2, b: 0 }) == (12, 21, 2)
