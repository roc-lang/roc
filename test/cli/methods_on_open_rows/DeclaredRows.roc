# A declaration can write a record or tag union that ends in its own
# parameter, so the parameter is the rest of a row. Comparing or hashing the
# declared type compares or hashes that rest too. An annotation states what
# that needs on the variable it passes, and a function without an annotation
# requires it by itself.

DeclaredRows :: [].{}

Tags(others) := { names : List(Str), value : [Known, ..others] }.{
	is_eq : _
	to_hash : _
}

Fields(others) := { names : List(Str), value : { id : U64, ..others } }.{
	is_eq : _
	to_hash : _
}

Listed(others) := { names : List(Str), values : List([Known, ..others]) }.{
	is_eq : _
	to_hash : _
}

Inner(a) := { names : List(Str), value : a }.{
	is_eq : _
	to_hash : _
}

Nested(others) := { inner : Inner([Known, ..others]) }.{
	is_eq : _
	to_hash : _
}

Keyed(others) := { dict : Dict([Known, ..others], Str) }.{
	is_eq : _
}

# The parameter's own type is the rest of the row, with nothing beside it.
Bare(others) := [Known, ..others].{
	is_eq : _
}

same_tags : Tags(others), Tags(others) -> Bool where [others.is_eq : others, others -> Bool]
same_tags = |x, y| x == y

same_fields : Fields(others), Fields(others) -> Bool where [others.is_eq : others, others -> Bool]
same_fields = |x, y| x == y

same_listed : Listed(others), Listed(others) -> Bool where [others.is_eq : others, others -> Bool]
same_listed = |x, y| x == y

same_nested : Nested(others), Nested(others) -> Bool where [others.is_eq : others, others -> Bool]
same_nested = |x, y| x == y

same_keyed : Keyed(others), Keyed(others) -> Bool where [others.is_eq : others, others -> Bool, others.to_hash : others, Hasher -> Hasher]
same_keyed = |x, y| x == y

keys : List(Tags(others)) -> U64 where [others.is_eq : others, others -> Bool, others.to_hash : others, Hasher -> Hasher]
keys = |items| Set.from_list(items).len()

same_inferred = |x, value| x == Tags.{ names: ["a"], value }

same_fields_inferred = |x, value| x == Fields.{ names: ["a"], value }

# Both the whole value and the rest of its row are compared.
bare : [Known, ..others], Bool -> Bare(others)
bare = |_, _| Bare.Known

rest_then_whole = |value| {
	rest = bare(value, Bool.True)
	rest == rest and value == value
}

whole_then_rest = |value| {
	rest = bare(value, Bool.True)
	value == value and rest == rest
}

extra_tag : U64 -> Tags([Extra(U64)])
extra_tag = |n| { names: ["a"], value: Extra(n) }

extra_field : Str -> Fields({ name : Str })
extra_field = |name| { names: ["a"], value: { id: 1, name } }

extra_listed : U64 -> Listed([Extra(U64)])
extra_listed = |n| { names: ["a"], values: [Known, Extra(n)] }

extra_nested : U64 -> Nested([Extra(U64)])
extra_nested = |n| { inner: { names: ["a"], value: Extra(n) } }

extra_keyed : U64 -> Keyed([Extra(U64)])
extra_keyed = |n| { dict: Dict.empty().insert(Extra(n), "v") }

expect same_tags(extra_tag(1), extra_tag(1))
expect !same_tags(extra_tag(1), extra_tag(2))
expect same_fields(extra_field("x"), extra_field("x"))
expect !same_fields(extra_field("x"), extra_field("y"))
expect same_listed(extra_listed(1), extra_listed(1))
expect !same_listed(extra_listed(1), extra_listed(2))
expect same_nested(extra_nested(1), extra_nested(1))
expect !same_nested(extra_nested(1), extra_nested(2))
expect same_keyed(extra_keyed(1), extra_keyed(1))
expect !same_keyed(extra_keyed(1), extra_keyed(2))
expect keys([extra_tag(1), extra_tag(2), extra_tag(1)]) == 2
expect same_inferred(extra_tag(1), Extra(1))
expect !same_inferred(extra_tag(1), Known)
expect same_fields_inferred(extra_field("x"), { id: 1, name: "x" })
expect !same_fields_inferred(extra_field("x"), { id: 1, name: "y" })
expect rest_then_whole(Known) and rest_then_whole(Extra(1.U64))
expect whole_then_rest(Known) and whole_then_rest(Extra(1.U64))
