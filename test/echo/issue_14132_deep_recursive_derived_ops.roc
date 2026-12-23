# repro for https://github.com/roc-lang/roc/issues/14132
# The derived parser, encoder, `is_eq`, `to_hash` and `Str.inspect` of a
# recursive type handle values nested far deeper than one native stack frame
# per level allows. The operation and the depth come from `args` so that the
# values are built or parsed at runtime. Every value is built and measured with
# a loop, so only the operation under test follows the nesting.

Tree := { kids : List(Tree) }.{
	parser_for : _
	encoder_for : _
	is_eq : _
	to_hash : _
}

build_tree : U64 -> Tree
build_tree = |n| {
	var $t = Tree.{ kids: [] }
	var $i = 0
	while $i < n {
		$t = Tree.{ kids: [$t] }
		$i = $i + 1
	}
	$t
}

tree_depth : Tree -> U64
tree_depth = |tree| {
	var $kids = tree.kids
	var $depth = 0
	while !$kids.is_empty() {
		$kids =
			match $kids {
				[kid, ..] => kid.kids
				[] => []
			}
		$depth = $depth + 1
	}
	$depth
}

tree_json : U64 -> Str
tree_json = |n| "${Str.repeat("{\"kids\":[", n)}{\"kids\":[]}${Str.repeat("]}", n)}"

tree_inspected : U64 -> Str
tree_inspected = |n| "${Str.repeat("{ kids: [", n)}{ kids: [] }${Str.repeat("] }", n)}"

Chain := [End, Link(Chain)].{
	parser_for : _
	encoder_for : _
}

build_chain : U64 -> Chain
build_chain = |n| {
	var $c = Chain.End
	var $i = 0
	while $i < n {
		$c = Chain.Link($c)
		$i = $i + 1
	}
	$c
}

chain_depth : Chain -> U64
chain_depth = |chain| {
	var $c = chain
	var $depth = 0
	var $done = False
	while !$done {
		match $c {
			End => {
				$done = True
			}
			Link(next) => {
				$c = next
				$depth = $depth + 1
			}
		}
	}
	$depth
}

chain_json : U64 -> Str
chain_json = |n| "${Str.repeat("{\"Link\":", n)}\"End\"${Str.repeat("}", n)}"

run : Str, U64 -> Str
run = |op, n|
	match op {
		"parse_record" => {
			parsed : Try(Tree, [InvalidJson(Str)])
			parsed = Json.parse(tree_json(n))
			match parsed {
				Ok(tree) => "depth ${tree_depth(tree).to_str()}"
				Err(InvalidJson(message)) => message
			}
		}
		"parse_tags" => {
			parsed : Try(Chain, [InvalidJson(Str)])
			parsed = Json.parse(chain_json(n))
			match parsed {
				Ok(chain) => "depth ${chain_depth(chain).to_str()}"
				Err(InvalidJson(message)) => message
			}
		}
		"encode_record" => if (Json.to_str(build_tree(n)) == tree_json(n)) "correct" else "wrong"
		"encode_tags" => if (Json.to_str(build_chain(n)) == chain_json(n)) "correct" else "wrong"
		"is_eq" => "${Str.inspect(build_tree(n) == build_tree(n))} ${Str.inspect(build_tree(n) == build_tree(n + 1))}"
		"to_hash" => "set of ${Set.empty().insert(build_tree(n)).len().to_str()}"
		"inspect" => if (Str.inspect(build_tree(n)) == tree_inspected(n)) "correct" else "wrong"
		_ => "unknown operation"
	}

main! = |args| {
	op = args.first() ?? ""
	n = U64.from_str(args.last() ?? "0") ?? 0
	echo!("${run(op, n)}\n")
	Ok({})
}
