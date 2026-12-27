# A body that makes the two record types one type leaves no call free to
# supply a different type for each.

TwoRowRecordsMadeOneRejected :: [].{}

Num := { id : U64, b : U64 }.{
	is_eq : Num, Num -> Bool
	is_eq = |_, _| True
}

Other := { id : U64, b : U64 }.{
	is_eq : Other, Other -> Bool
	is_eq = |_, _| False
}

has : List({ id : U64, ..r }), { id : U64, ..r } -> Bool where [r.is_eq : r, r -> Bool]
has = |items, item| items.contains(item)

expect has([Num.{ id: 1, b: 2 }], Other.{ id: 1, b: 2 })
