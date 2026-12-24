# repro for https://github.com/roc-lang/roc/issues/14132
# The derived operations handle values nested through the types whose own
# methods call the methods of their type parameters: `Dict`, `Set` and `Try`.
# The depths come from `args` so that the values are built at runtime.
Dir := {
	name : Str,
	entries : Dict(Str, Entry),
	link : Try(List(Entry), [Missing]),
}.{
	parser_for : _
	encoder_for : _
	is_eq : _
	to_hash : _
}

Entry := [File(Str, U64), Sub(Dir), Pair(Entry, Entry), Many(List(Dir))].{
	parser_for : _
	encoder_for : _
	is_eq : _
	to_hash : _
}

# Each level is a set that holds the level below, so a set's items are keys
# whose own keys are nested.
Nest := { inner : Set(Nest) }.{
	is_eq : _
	to_hash : _
}

build_dir : U64, U64 -> Dir
build_dir = |n, size| {
	leaf = Entry.File("a leaf with a name long enough for the heap", size)
	var $dir = Dir.{ name: "root", entries: Dict.empty().insert("leaf", leaf), link: Err(Missing) }
	var $i = 0
	while $i < n {
		sub = Entry.Sub($dir)
		$dir =
			if $i % 3 == 0 {
				Dir.{ name: "dict", entries: Dict.empty().insert("sub", sub).insert("leaf", leaf), link: Err(Missing) }
			} else if $i % 3 == 1 {
				Dir.{ name: "pair", entries: Dict.empty(), link: Ok([leaf, Entry.Pair(sub, leaf)]) }
			} else {
				Dir.{ name: "many", entries: Dict.empty(), link: Ok([Entry.Many([$dir]), leaf]) }
			}
		$i = $i + 1
	}
	$dir
}

build_nest : U64 -> Nest
build_nest = |n| {
	var $nest = Nest.{ inner: Set.empty() }
	var $i = 0
	while $i < n {
		$nest = Nest.{ inner: Set.empty().insert($nest).insert(Nest.{ inner: Set.empty() }) }
		$i = $i + 1
	}
	$nest
}

parse_dir : Str -> Try(Dir, [InvalidJson(Str)])
parse_dir = |json| Json.parse(json)

depth_arg : List(Str), U64 -> U64
depth_arg = |args, index| U64.from_str(args.get(index) ?? "0") ?? 0

main! = |args| {
	n = depth_arg(args, 0)
	dir = build_dir(n, 3)
	echo!("eq ${Str.inspect(dir == build_dir(n, 3))} ${Str.inspect(dir == build_dir(n, 4))}\n")
	echo!("hash ${Set.empty().insert(dir).insert(build_dir(n, 3)).insert(build_dir(n, 4)).len().to_str()}\n")

	shallow = build_dir(depth_arg(args, 1), 3)
	echo!("inspect ${Str.inspect(shallow).count_utf8_bytes().to_str()}\n")
	json = Json.to_str(shallow)
	echo!("round trip ${Str.inspect(parse_dir(json) == Ok(shallow))}\n")
	match parse_dir(json.drop_suffix("}")) {
		Ok(_) => echo!("parsed text that ends early\n")
		Err(InvalidJson(message)) => echo!("${message}\n")
	}

	keys = depth_arg(args, 2)
	nest = build_nest(keys)
	echo!("keys ${Str.inspect(nest == build_nest(keys))} ${Str.inspect(nest == build_nest(keys + 1))} ${Str.inspect(nest).count_utf8_bytes().to_str()}\n")
	Ok({})
}
