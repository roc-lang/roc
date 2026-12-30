sum_until = |xs| {
	var $acc = 0.U64
	for x in xs {
		if x == 0 {
			break
		}
		$acc = $acc + x
	}
	while $acc > 100 {
		$acc = $acc - 10
	}
	$acc
}
#