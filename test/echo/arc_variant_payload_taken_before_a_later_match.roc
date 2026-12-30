# One variant's fields are given away in the first match, so the later exits
# release `source` by its tag. The other two variants reach that release still
# holding all of theirs.
Paths : [Column, Flow, Fixed({ pages : List(Str), ranges : List(U64) })]

build : List(U64), Paths -> Str
build = |kinds, source| {
	paths = match source {
		Flow => ["flow"]
		Fixed(fixed) => List.concat(fixed.pages, fixed.ranges.map(|n| n.to_str()))
		Column => ["column"]
	}
	var $out = Str.join_with(paths, ",")
	for kind in kinds {
		root = match source {
			Flow => "f"
			Fixed(_) => "x"
			Column => "c"
		}
		$out = "${$out} ${root}${kind.to_str()}"
	}
	$out
}

main! = |args| {
	count = args.len()
	first = args.first() ?? "none"
	echo!(build([count, 2], Fixed({ pages: [first, "a page with a long enough name to allocate"], ranges: [count] })))
	echo!(build([count, 2], Flow))
	echo!(build([count, 2], Column))
	Ok({})
}
