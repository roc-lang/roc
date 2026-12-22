# A function can pass a row variable's requirement about two record types
# ending in the variable on to another function that states the same
# requirement, whether its own annotation states it or it has none: each
# record type keeps its own requirement, and each call answers both with the
# types it supplies.

TwoRowRecordsForwarded :: [].{}

Num := { id : U64, b : U64 }.{
	is_eq : Num, Num -> Bool
	is_eq = |_, _| Bool.True

	foo : Num, Num -> Bool
	foo = |_, _| Bool.True
}

Text := { key : U64, b : U64 }.{
	is_eq : Text, Text -> Bool
	is_eq = |_, _| Bool.False

	foo : Text, Text -> Bool
	foo = |_, _| Bool.False
}

Other := { id : U64, b : U64 }.{
	is_eq : Other, Other -> Bool
	is_eq = |_, _| Bool.False
}

both : { id : U64, ..r }, { key : U64, ..r } -> (Bool, Bool) where [r.is_eq : r, r -> Bool]
both = |x, y| (x == x, y == y)

forward : { id : U64, ..r }, { key : U64, ..r } -> (Bool, Bool) where [r.is_eq : r, r -> Bool]
forward = |x, y| both(x, y)

forward_inferred = |x, y| both(x, y)

foo_both : { id : U64, ..r }, { key : U64, ..r } -> (Bool, Bool) where [r.foo : r, r -> Bool]
foo_both = |x, y| (x.foo(x), y.foo(y))

foo_forward : { id : U64, ..r }, { key : U64, ..r } -> (Bool, Bool) where [r.foo : r, r -> Bool]
foo_forward = |x, y| foo_both(x, y)

foo_forward_inferred = |x, y| foo_both(x, y)

# Two record types of one shape ending in one row variable are still two
# record types: a call can supply a different named type for each.
same : { id : U64, ..r }, { id : U64, ..r } -> (Bool, Bool) where [r.is_eq : r, r -> Bool]
same = |x, y| (x == x, y == y)

same_forward : { id : U64, ..r }, { id : U64, ..r } -> (Bool, Bool) where [r.is_eq : r, r -> Bool]
same_forward = |x, y| same(x, y)

same_forward_inferred = |x, y| same(x, y)

expect forward(Num.{ id: 1, b: 2 }, Text.{ key: 1, b: 2 }) == (Bool.True, Bool.False)
expect forward({ id: 1, b: 2 }, { key: 1, b: 2 }) == (Bool.True, Bool.True)
expect forward_inferred(Num.{ id: 1, b: 2 }, Text.{ key: 1, b: 2 }) == (Bool.True, Bool.False)
expect forward_inferred({ id: 1, b: 2 }, { key: 1, b: 2 }) == (Bool.True, Bool.True)
expect foo_forward(Num.{ id: 1, b: 2 }, Text.{ key: 1, b: 2 }) == (Bool.True, Bool.False)
expect foo_forward_inferred(Num.{ id: 1, b: 2 }, Text.{ key: 1, b: 2 }) == (Bool.True, Bool.False)
expect same(Num.{ id: 1, b: 2 }, Other.{ id: 1, b: 2 }) == (Bool.True, Bool.False)
expect same_forward(Num.{ id: 1, b: 2 }, Other.{ id: 1, b: 2 }) == (Bool.True, Bool.False)
expect same_forward({ id: 1, b: 2 }, { id: 3, b: 4 }) == (Bool.True, Bool.True)
expect same_forward_inferred(Num.{ id: 1, b: 2 }, Other.{ id: 1, b: 2 }) == (Bool.True, Bool.False)
