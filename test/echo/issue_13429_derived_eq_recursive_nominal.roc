# Repro for https://github.com/roc-lang/roc/issues/13429
# Derived equality and hashing of a structural value that holds a recursive
# nominal give the same answers under every specialization strategy.
N := [Leaf, Node(N)].{
	is_eq : _
	to_hash : _
}

leaf = |_z| { id: N.Leaf }

node = |_z| { id: N.Node(N.Leaf) }

tagged : U64 -> [A(N)]
tagged = |n| if (n == 0) A(N.Leaf) else A(N.Node(N.Leaf))

Key :: { n : U64 }.{
	is_eq : Key, Key -> Bool
	is_eq = |a, b| a.n == b.n

	to_hash : Key, Hasher -> Hasher
	to_hash = |value, hasher| tagged(value.n).to_hash(hasher)
}

main! = |args| {
	n = List.len(args)
	records = (leaf(n) == node(n), node(n) == node(n), leaf(n) != node(n))
	tags = (tagged(n) == tagged(n + 1), tagged(n + 1) == tagged(n + 2), tagged(n) != tagged(n + 1))
	keys = Set.empty().insert(Key.{ n: n }).insert(Key.{ n: n + 1 }).insert(Key.{ n: n })
	echo!("${Str.inspect(records)} ${Str.inspect(tags)} ${keys.len().to_str()}")
	Ok({})
}
