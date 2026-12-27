# A parser use whose result's payload only a map_ok callback's parameter
# reaches is rejected: the callback's method call resolves from its receiver,
# so nothing determines the payload's type. Running the program anyway crashes
# at the rejected Json.parse use, in every lowering mode.
parse_dropped : Str -> Try(List(U64), [InvalidJson(Str)])
parse_dropped = |text| Json.parse(text).map_ok(|l| l.drop_last(1))

main! = |args| {
	suffix = Str.join_with(args.drop_first(1), "")
	echo!(Str.inspect(parse_dropped(Str.concat("[1,2,3]", suffix))))
	Ok({})
}
