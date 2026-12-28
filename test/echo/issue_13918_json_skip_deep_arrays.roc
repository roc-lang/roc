# repro for https://github.com/roc-lang/roc/issues/13918
# Json.parse skips a field the target type lacks even when that field holds
# arrays nested far deeper than one native stack frame per level allows. The
# caller gets a result it can handle: either the parsed record (`y` is 1) or
# an `InvalidJson` error from a nesting limit, never a stack overflow. The
# depth comes from `args` so the parse runs at runtime.

parse_record : Str -> Try({ y : I64 }, [InvalidJson(Str)])
parse_record = |text| Json.parse(text)

main! = |args| {
	depth = U64.from_str(args.last() ?? "0") ?? 0
	text = "{\"x\":".concat(Str.repeat("[", depth)).concat(Str.repeat("]", depth)).concat(",\"y\":1}")
	outcome =
		match parse_record(text) {
			Ok({ y: 1 }) => "handled"
			Err(InvalidJson(_)) => "handled"
			other => "wrong: ${Str.inspect(other)}"
		}
	echo!("${outcome}\n")
	Ok({})
}
