# repro for https://github.com/roc-lang/roc/issues/13670
# Well-formed JSON that does not fit the requested type reports what was
# expected and what was found, while malformed JSON keeps its syntax error.
# The input depends on the command line so the parse runs at runtime.
main! = |args| {
	suffix = Str.join_with(args.drop_first(1), "")

	wrong_shape : Try(List(Str), _)
	wrong_shape = Json.parse(Str.concat("{\"a\": \"b\"}", suffix))
	echo!("wrong shape: ${Str.inspect(wrong_shape)}\n")

	wrong_field : Try({ name : Str, age : U64 }, _)
	wrong_field = Json.parse(Str.concat("{\"name\": \"x\", \"age\": \"42\"}", suffix))
	echo!("wrong field: ${Str.inspect(wrong_field)}\n")

	broken : Try(List(Str), _)
	broken = Json.parse(Str.concat("[\"a\",", suffix))
	echo!("broken: ${Str.inspect(broken)}\n")

	out_of_range : Try(List(U8), _)
	out_of_range = Json.parse(Str.concat("[1, 300]", suffix))
	echo!("out of range: ${Str.inspect(out_of_range)}\n")

	too_many : Try((U8, U8), _)
	too_many = Json.parse(Str.concat("[1, 2, 3]", suffix))
	echo!("too many: ${Str.inspect(too_many)}\n")

	too_few : Try((U8, U8, U8), _)
	too_few = Json.parse(Str.concat("[1]", suffix))
	echo!("too few: ${Str.inspect(too_few)}\n")

	malformed_object : Try(List(Str), _)
	malformed_object = Json.parse(Str.concat("{\"a\" \"b\"}", suffix))
	echo!("malformed object: ${Str.inspect(malformed_object)}\n")

	Ok({})
}
