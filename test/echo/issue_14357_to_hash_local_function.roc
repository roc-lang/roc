# repro for https://github.com/roc-lang/roc/issues/14357
#
# An annotated `to_hash` calls a local function without an annotation, which
# hashes a tuple into the hasher it is given. The set holds one key: prints `1`.
Key := { n : U64 }.{
	is_eq : _

	to_hash : Key, Hasher -> Hasher
	to_hash = |key, hasher| {
		add = |value, h| (value.n, value.n).to_hash(h)
		add(key, hasher)
	}
}

main! = |args| {
	keys = Set.empty().insert(Key.{ n: args.len() })
	echo!(keys.len().to_str())
	Ok({})
}
