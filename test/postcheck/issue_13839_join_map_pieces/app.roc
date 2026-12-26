app [probe] { pf: platform "./platform/main.roc" }

# https://github.com/roc-lang/roc/issues/13839
# `probe(k)` sums `k` eight-item ranges, joined by `join_map` because their
# number is only known at runtime.
probe : U64 -> U64
probe = |k| {
	pieces = List.repeat(8.U64, k)
	var $sum = 0.U64
	for x in pieces.iter().join_map(|len| (0..<len).iter()) {
		$sum = $sum + x
	}
	$sum
}
