# repro for https://github.com/roc-lang/roc/issues/14357
#
# A custom `to_hash` without an annotation hashes a tag union returned by a
# function without an annotation. The set finds the equal key: prints `True`.
P := { n : U8 }.{
	to_hash = |p, h| tagged(p.n).to_hash(h)
	is_eq : _
}

tagged = |n| if n == 0 { A } else { B }

main! = |_args| {
	s = Set.single(P.{ n: 1 })
	echo!("${Str.inspect(s.contains(P.{ n: 1 }))}\n")
	Ok({})
}
