# A function passes a row variable's encoder requirement on to the function
# it calls, which each caller answers with the whole record it supplies: a
# method whose new row is its table's row without `id`, through a wrapper
# whose annotation states the requirement, and an unannotated forward of an
# encoding function.
Table(row) := { name : Str }.{
	create_new : Table({ id : Str, ..new }), { ..new } -> Str where [new.Encoding.Json.Encodable([])]
	create_new = |Table.({ name }), new| "${name} ${Encoding.Json.to_str(new)}"
}

User : { id : Str, name : Str, age : I64 }

users : Table(User)
users = Table.({ name: "user" })

wrapper : Table({ id : Str, ..new }), { ..new } -> Str where [new.Encoding.Json.Encodable([])]
wrapper = |t, new| t.create_new(new)

encode : { id : Str, ..r } -> Str where [r.Encoding.Json.Encodable([])]
encode = |r| Encoding.Json.to_str(r)

forward = |r| encode(r)

main! = |_args| {
	echo!(wrapper(users, { name: "x", age: 2 }))
	echo!(forward({ id: "i", name: "x" }))
	Ok({})
}
