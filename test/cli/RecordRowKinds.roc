RecordRowKinds :: [].{}

# A variable written after a record's `..` is the record of the other fields
# wherever it stands: a nominal type's argument for such a formal, a rest
# binder, and the ordinary type `r` of `pick` below.
Extended(b) := { r6 : U8, ..b }

Account := { id : U64, name : Str }

get_id : { id : U64, ..others } -> U64
get_id = |record| record.id

set_name : { name : Str, ..others }, Str -> { name : Str, ..others }
set_name = |record, name| { ..record, name }

remove_name = |person|
	match person {
		{ name, ..rest } => Pair(name, rest)
	}

pick : { a : I64, ..r }, r -> I64
pick = |x, _| x.a

with_extra : Extended({ extra : Str })
with_extra = Extended.{ r6: 1, extra: "hi" }

# A bare `Extended` leaves its argument a variable only the record kind
# constrains, so it is the empty record.
plain : Extended
plain = Extended.{ r6: 2 }

r6_of : Extended(b) -> U8
r6_of = |t| t.r6

# Nothing constructs an element here, so the bare `Extended` argument stays
# unconstrained until it is sealed.
count : List(Extended) -> U64
count = |items| List.len(items)

expect get_id({ id: 1, name: "x" }) == 1
expect get_id(Account.{ id: 7, name: "S" }) == 7
expect set_name({ name: "a", x: 1.U8 }, "b").name == "b"
expect remove_name({ name: "Sam", age: 32.U8 }) == Pair("Sam", { age: 32.U8 })
expect pick({ a: 3, b: 1.U8 }, { b: 2.U8 }) == 3
expect r6_of(with_extra) == 1
expect r6_of(plain) == 2
expect count([]) == 0
