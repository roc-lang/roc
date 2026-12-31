CountLoops :: [].{
	sum_below : U64 -> U64
	sum_below = |n| {
		var $i = 0.U64
		var $sum = 0.U64
		while $i < n {
			$sum = $sum + $i
			$i = $i + 1
		}
		$sum
	}

	count_down : U64 -> U64
	count_down = |n| {
		var $left = n
		var $steps = 0.U64
		while $left != 0 {
			$left = $left - 1
			$steps = $steps + 2
		}
		$steps
	}

	either_step : U64 -> U64
	either_step = |n| {
		var $i = 0.U64
		while True {
			if $i >= n {
				break
			}
			$i = if $i % 2 == 0 {
				$i + 3
			} else {
				$i.plus(1)
			}
		}
		$i
	}

	signed_rise : I32 -> I32
	signed_rise = |start| {
		var $at = start
		while $at < 10 {
			$at = $at + 1
		}
		$at
	}

	unrelated_condition : List(U8) -> U64
	unrelated_condition = |bytes| {
		var $i = 0.U64
		while (List.get(bytes, $i) ?? 0) != 0 {
			$i = $i + 1
		}
		$i
	}

	varying_then_fixed : U64, U64 -> U64
	varying_then_fixed = |n, skip| {
		var $i = 0.U64
		while $i < n {
			$i = $i + skip
			$i = $i + 1
		}
		$i
	}
}

expect CountLoops.sum_below(5) == 10
expect CountLoops.count_down(4) == 8
expect CountLoops.either_step(10) == 11
expect CountLoops.signed_rise(7) == 10
expect CountLoops.unrelated_condition([3, 2, 1, 0, 9]) == 3
expect CountLoops.varying_then_fixed(10, 2) == 12
