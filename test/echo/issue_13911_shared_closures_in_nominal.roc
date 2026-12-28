# Related to https://github.com/roc-lang/roc/issues/13911
# A top-level nominal value holding closures in its backing, extended in two
# places by the same number of closures, must call each closure's own body at
# both. The nominal type alone does not say which closures its backing holds.

Checks := { tests : List(U64 -> Bool) }.{
	extend : Checks, List(U64 -> Bool) -> Checks
	extend = |checks, more| { tests: checks.tests.concat(more) }

	hits : Checks, U64 -> Str
	hits = |checks, n| Str.inspect(checks.tests.map(|test| test(n)))
}

common : Checks
common = { tests: [|n| n == 1, |n| n == 2] }

own : [First, Second] -> List(U64 -> Bool)
own = |which| match which {
	First => [|n| n == 7]
	Second => [|n| n == 6]
}

main! = |_args| {
	first = common.extend(own(First))
	second = common.extend(own(Second))
	echo!("first at 1: ${first.hits(1)}\n")
	echo!("first at 7: ${first.hits(7)}\n")
	echo!("second at 1: ${second.hits(1)}\n")
	echo!("second at 6: ${second.hits(6)}\n")
	Ok({})
}
