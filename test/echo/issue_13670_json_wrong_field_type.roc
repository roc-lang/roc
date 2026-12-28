# repro for https://github.com/roc-lang/roc/issues/13670
# A record field holding well-formed JSON of the wrong kind reports the
# expected and found kinds. The input depends on the command line so the
# parse runs at runtime.
main! = |args| {
	suffix = Str.join_with(args.drop_first(1), "")

	wrong_field : Try({ name : Str, age : U64 }, _)
	wrong_field = Json.parse(Str.concat("{\"name\": \"x\", \"age\": \"42\"}", suffix))
	echo!("wrong field: ${Str.inspect(wrong_field)}\n")

	Ok({})
}
