# repro for https://github.com/roc-lang/roc/issues/14132
# The one field of this record is the recursive one, so the parser's state holds
# no value at all until the nested call returns.
Nest := {
	kids : List(Nest),
}.{
	parser_for : _
}

depth : Nest -> U64
depth = |nest| {
	var $nest = nest
	var $count = 0
	while Bool.True {
		match $nest.kids {
			[kid, ..] => {
				$nest = kid
				$count = $count + 1
			}
			[] => return $count
		}
	}
}

main! = |args| {
	n = U64.from_str(args.first() ?? "0") ?? 0
	parsed : Try(Nest, [InvalidJson(Str)])
	parsed = Json.parse("${Str.repeat("{\"kids\":[", n)}{\"kids\":[]}${Str.repeat("]}", n)}")
	match parsed {
		Ok(nest) => echo!("depth ${depth(nest).to_str()}\n")
		Err(InvalidJson(message)) => echo!("${message}\n")
	}
	Ok({})
}
