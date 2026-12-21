app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/13839
# `probe(k)` sums a right-nested chain of `k` concatenated eight-item ranges,
# `concat(p0, concat(p1, ... concat(p_{k-1}, empty)))`. Each item is reached
# in amortized constant work, so the whole iteration is linear in `k`.
probe : U64 -> U64
probe = |k| {
	pieces = List.repeat(8.U64, k)
	var $sum = 0.U64
	for x in pieces.fold_rev([].iter(), |len, acc| (0..<len).iter().concat(acc)) {
		$sum = $sum + x
	}
	$sum
}
