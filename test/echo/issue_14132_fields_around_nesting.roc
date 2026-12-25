# repro for https://github.com/roc-lang/roc/issues/14132
# A recursive record's fields keep their values wherever the text puts them:
# those read before the nested values wait until every nested value is read.
# The depth comes from `args` so that the values are parsed at runtime.
Node := {
	id : U64,
	name : Str,
	kids : List(Node),
	flag : Bool,
	ratio : Dec,
	note : Try(Str, [Missing]),
	code : Try(I32, [Missing]),
	side : [None, Both(U8, Node, Str, Node, U16)],
}.{
	parser_for : _
}

leaf : U64 -> Str
leaf = |id| "{\"kids\":[],\"side\":\"None\",\"ratio\":0.5,\"flag\":true,\"name\":\"a leaf with a name long enough for the heap\",\"id\":${id.to_str()}}"

# The text before and after the nested value of level `i`, whose fields are in an
# order of their own at each of four levels.
around : U64 -> { before : Str, after : Str }
around = |i| {
	id = "\"id\":${i.to_str()}"
	name = "\"name\":\"level ${i.to_str()} has a name long enough for the heap\""
	flag = "\"flag\":${if (i % 2 == 0) "true" else "false"}"
	ratio = "\"ratio\":${i.to_str()}.25"
	note = "\"note\":\"note ${i.to_str()}\""
	code = "\"code\":-${i.to_str()}"
	none = "\"side\":\"None\""
	match i % 4 {
		0 => { before: "{${id},${name},${flag},${ratio},${note},${code},${none},\"kids\":[", after: "]}" }
		1 => { before: "{\"kids\":[${leaf(i)},", after: ",${leaf(i + 1)}],${code},${note},${ratio},${flag},${name},${id},${none}}" }
		2 => { before: "{${flag},${id},${code},\"kids\":[", after: "],${none},${name},${note},${ratio}}" }
		_ => { before: "{${name},${ratio},\"side\":{\"Both\":[7,", after: ",\"between\",${leaf(i)},${i.to_str()}]},${id},\"kids\":[${leaf(i)}],${flag}}" }
	}
}

json : U64 -> Str
json = |n| {
	var $before = Str.with_capacity(300 * n)
	var $afters = []
	var $i = 0
	while $i < n {
		{ before, after } = around($i)
		$before = $before.concat(before)
		$afters = $afters.append(after)
		$i = $i + 1
	}
	var $text = $before.concat(leaf(n))
	while !$afters.is_empty() {
		$text = $text.concat($afters.last() ?? "")
		$afters = $afters.drop_last(1)
	}
	$text
}

is_leaf : Node, U64 -> Bool
is_leaf = |node, id|
	node.id == id and node.name == "a leaf with a name long enough for the heap" and node.flag and node.ratio == 0.5 and node.kids.is_empty()

# Whether the node at level `i` has the values its text gave it.
is_level : Node, U64 -> Bool
is_level = |node, i| {
	has_optional = i % 4 != 3
	node.id == i
		and node.name == "level ${i.to_str()} has a name long enough for the heap"
		and node.flag == (i % 2 == 0)
		and node.ratio == i.to_dec() + 0.25
		and node.note == (if (has_optional) Ok("note ${i.to_str()}") else Err(Missing))
		and node.code == (if (has_optional) Ok(0 - i.to_i32_wrap()) else Err(Missing))
}

# How many levels hold every value their text gave them.
intact : Node, U64 -> U64
intact = |root, n| {
	var $node = root
	var $i = 0
	while $i < n {
		if !is_level($node, $i) {
			return $i
		}
		match ($node.side, $node.kids) {
			(None, [kid]) => {
				$node = kid
			}
			(None, [first, kid, last]) => {
				if !is_leaf(first, $i) or !is_leaf(last, $i + 1) {
					return $i
				}
				$node = kid
			}
			(Both(7, kid, "between", other, count), [only]) => {
				if !is_leaf(other, $i) or !is_leaf(only, $i) or count.to_u64() != $i {
					return $i
				}
				$node = kid
			}
			_ => return $i
		}
		$i = $i + 1
	}
	if (is_leaf($node, n)) $i + 1 else $i
}

main! = |args| {
	n = U64.from_str(args.first() ?? "0") ?? 0
	parsed : Try(Node, [InvalidJson(Str)])
	parsed = Json.parse(json(n))
	match parsed {
		Ok(root) => echo!("intact ${intact(root, n).to_str()}\n")
		Err(InvalidJson(message)) => echo!("${message}\n")
	}
	Ok({})
}
