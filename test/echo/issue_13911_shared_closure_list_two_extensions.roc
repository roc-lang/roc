# repro for https://github.com/roc-lang/roc/issues/13911
# A top-level list of closures extended in two places by the same number of
# closures of the same type must call each closure's own body in both lists:
# `first` behaves as `[n == 1, n == 2, n == 7]` and `second` as
# `[n == 1, n == 2, n == 6]`.

common : List(U64 -> Bool)
common = [|n| n == 1, |n| n == 2]

own : [First, Second] -> List(U64 -> Bool)
own = |which| match which {
	First => [|n| n == 7]
	Second => [|n| n == 6]
}

hits : List(U64 -> Bool), U64 -> Str
hits = |tests, n| Str.inspect(tests.map(|test| test(n)))

main! = |_args| {
	first = common.concat(own(First))
	second = common.concat(own(Second))
	echo!("first at 1: ${hits(first, 1)}\n")
	echo!("first at 2: ${hits(first, 2)}\n")
	echo!("first at 7: ${hits(first, 7)}\n")
	echo!("second at 1: ${hits(second, 1)}\n")
	echo!("second at 2: ${hits(second, 2)}\n")
	echo!("second at 6: ${hits(second, 6)}\n")
	Ok({})
}
