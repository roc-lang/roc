Finite :: [].{
	custom : U8 -> U8
	custom = |n| n + 1

	fail : Str -> U8
	fail = |message| crash message

	steps : U64 -> List(U64)
	steps = |n| Iter.bounded(n, 3, |state| Ok((state, state))).collect()

	read : U64, (U64 => Try((U8, U64), [NoMore])) -> Stream(U8)
	read = |n, advance!| Stream.bounded(0, n, advance!)
}

Tree := [Leaf, Branch(List(Tree))]

Lazy := [Done, Later(() -> Lazy)]

expect Finite.custom(0) == 1
expect Finite.steps(5) == [5, 5, 5]
expect {
	var $count = 0.U64
	for _ in 0.U64..<3 {
		$count = $count + 1
	}
	$count == 3
}
