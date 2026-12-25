# repro for https://github.com/roc-lang/roc/issues/14132
# The derived operations of a generic recursive type handle deeply nested
# values too. With --specialize=no one body serves every element type, so what
# waits at each level includes values whose size is only known at runtime. The
# operation and the depth come from `args` so that the values are built or
# parsed at runtime.

Tree(k) := { key : k, kids : List(Tree(k)) }.{
	parser_for : _
	encoder_for : _
	is_eq : _
	to_hash : _
}

build_tree : k, U64 -> Tree(k)
build_tree = |key, n| {
	var $t = Tree.{ key, kids: [] }
	var $i = 0
	while $i < n {
		$t = Tree.{ key, kids: [$t] }
		$i = $i + 1
	}
	$t
}

# How deep the tree is, counting only the levels that kept `key`.
tree_depth : Tree(k), k -> U64 where [k.is_eq : k, k -> Bool]
tree_depth = |tree, key| {
	var $kids = tree.kids
	var $depth = 0
	while !$kids.is_empty() {
		$kids =
			match $kids {
				[kid, ..] if kid.key == key => kid.kids
				_ => return $depth
			}
		$depth = $depth + 1
	}
	$depth
}

tree_json : Str, U64 -> Str
tree_json = |key, n| "${Str.repeat("{\"key\":${key},\"kids\":[", n)}{\"key\":${key},\"kids\":[]}${Str.repeat("]}", n)}"

tree_inspected : Str, U64 -> Str
tree_inspected = |key, n| "${Str.repeat("{ key: ${key}, kids: [", n)}{ key: ${key}, kids: [] }${Str.repeat("] }", n)}"

same : a, a -> Bool where [a.is_eq : a, a -> Bool]
same = |a, b| a == b

run : Str, U64 -> Str
run = |op, n| {
	text = "a key long enough to need the heap"
	match op {
		"parse" => {
			strs : Try(Tree(Str), [InvalidJson(Str)])
			strs = Json.parse(tree_json("\"${text}\"", n))
			nums : Try(Tree(U64), [InvalidJson(Str)])
			nums = Json.parse(tree_json("7", n))
			match (strs, nums) {
				(Ok(a), Ok(b)) => "depth ${tree_depth(a, text).to_str()} ${tree_depth(b, 7).to_str()}"
				_ => "wrong"
			}
		}
		"encode" => {
			strs = Json.to_str(build_tree(text, n)) == tree_json("\"${text}\"", n)
			nums = Json.to_str(build_tree(7.U64, n)) == tree_json("7", n)
			if (strs and nums) "correct" else "wrong"
		}
		"is_eq" => {
			strs = same(build_tree(text, n), build_tree(text, n))
			nums = same(build_tree(7.U64, n), build_tree(7.U64, n))
			differ = same(build_tree(text, n), build_tree(text, n + 1))
			"${Str.inspect(strs)} ${Str.inspect(nums)} ${Str.inspect(differ)}"
		}
		"to_hash" => {
			strs = Set.empty().insert(build_tree(text, n)).len()
			nums = Set.empty().insert(build_tree(7.U64, n)).len()
			"sets of ${strs.to_str()} ${nums.to_str()}"
		}
		"inspect" => {
			strs = Str.inspect(build_tree(text, n)) == tree_inspected("\"${text}\"", n)
			nums = Str.inspect(build_tree(7.U64, n)) == tree_inspected("7", n)
			if (strs and nums) "correct" else "wrong"
		}
		_ => "unknown operation"
	}
}

main! = |args| {
	op = args.first() ?? ""
	n = U64.from_str(args.last() ?? "0") ?? 0
	echo!("${run(op, n)}\n")
	Ok({})
}
