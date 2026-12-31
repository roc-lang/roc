FlagLoops :: [].{
	first_at_least : List(U64), U64 -> U64
	first_at_least = |items, limit| {
		var $searching = True
		var $i = 0.U64
		var $found = 0.U64
		while $searching {
			item = List.get(items, $i) ?? limit
			if item >= limit {
				$found = item
				$searching = False
			} else {
				$i = $i + 1
			}
		}
		$found
	}

	once : U64 -> U64
	once = |n| {
		var $done = False
		var $total = 0.U64
		while !$done {
			$total = $total + n
			$done = True
		}
		$total
	}

	halve_until : U64, U64 -> U64
	halve_until = |start, floor| {
		var $going = True
		var $value = start
		var $steps = 0.U64
		while $going and $value > floor {
			if $value % 2 == 1 {
				$going = False
				continue
			}
			$value = $value // 2
			$steps = $steps + 1
		}
		$steps
	}

	first_or_zero : List(U64) -> U64
	first_or_zero = |items| {
		var $first = 0.U64
		while List.len(items) > 0 {
			$first = List.get(items, 0) ?? 0
			break
		}
		$first
	}
}

expect FlagLoops.first_at_least([1, 5, 9, 2], 4) == 5
expect FlagLoops.first_at_least([1, 2], 4) == 4
expect FlagLoops.once(7) == 7
expect FlagLoops.halve_until(40, 1) == 3
expect FlagLoops.first_or_zero([8, 9]) == 8
