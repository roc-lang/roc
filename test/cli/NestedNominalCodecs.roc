# Each type holds the previous one twice, so the paths to the first type double
# with every type.
T0 : U64
T1 := { a : List(T0), b : List(T0) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T2 := { a : List(T1), b : List(T1) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T3 := { a : List(T2), b : List(T2) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T4 := { a : List(T3), b : List(T3) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T5 := { a : List(T4), b : List(T4) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T6 := { a : List(T5), b : List(T5) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T7 := { a : List(T6), b : List(T6) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T8 := { a : List(T7), b : List(T7) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T9 := { a : List(T8), b : List(T8) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T10 := { a : List(T9), b : List(T9) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T11 := { a : List(T10), b : List(T10) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T12 := { a : List(T11), b : List(T11) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T13 := { a : List(T12), b : List(T12) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T14 := { a : List(T13), b : List(T13) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T15 := { a : List(T14), b : List(T14) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T16 := { a : List(T15), b : List(T15) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T17 := { a : List(T16), b : List(T16) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T18 := { a : List(T17), b : List(T17) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T19 := { a : List(T18), b : List(T18) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}
T20 := { a : List(T19), b : List(T19) }.{
	encoder_for : _
	parser_for : _
	is_eq : _
}

empty : T20
empty = T20.{ a: [], b: [] }

nested : T20
nested = T20.{ a: [T19.{ a: [], b: [] }], b: [] }

expect Json.to_str(empty) == "{\"a\":[],\"b\":[]}"

expect {
	text = Json.to_str(nested)
	parsed : Try(T20, _)
	parsed = Json.parse(text)
	parsed == Ok(nested)
}

main! = |_| {
	echo!(Json.to_str(nested))
	Ok({})
}
