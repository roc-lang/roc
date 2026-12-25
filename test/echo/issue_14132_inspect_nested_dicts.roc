# repro for https://github.com/roc-lang/roc/issues/14132
# Rendering dictionaries and sets nested in each other takes time proportional
# to the text it makes: copying the text of the values below at each level
# would take hours at the depth this test runs. The depth comes from `args` so
# that the values are built at runtime.
Nest := [Leaf, In(Dict(U64, Nest)), Items(Set(List(U64)), Dict(Str, Nest))]

build : U64 -> Nest
build = |n| {
	var $nest = Nest.Leaf
	var $i = 0
	while $i < n {
		$nest =
			if $i % 2 == 0 {
				Nest.In(Dict.empty().insert($i % 10, $nest))
			} else {
				Nest.Items(Set.empty().insert([1, 2]).insert([]), Dict.empty().insert("a", $nest).insert("b", Leaf))
			}
		$i = $i + 1
	}
	$nest
}

main! = |args| {
	n = U64.from_str(args.get(0) ?? "0") ?? 0
	echo!("${Str.inspect(build(3))}\n")
	echo!("${Str.inspect({ empty: Dict.empty().insert(1.U8, "x").remove(1), none: Set.empty().insert("x").remove("x") })}\n")
	echo!("${Str.inspect(build(n)).count_utf8_bytes().to_str()}\n")
	Ok({})
}
