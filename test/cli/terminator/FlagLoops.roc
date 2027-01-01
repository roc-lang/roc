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

	## The second half of each round runs only while the flag is still set.
	## Once it is cleared, the round that cleared it is the last one.
	count_below : List(U64), U64 -> U64
	count_below = |items, limit| {
		var $walking = True
		var $i = 0.U64
		var $count = 0.U64
		while $walking {
			item = List.get(items, $i) ?? limit
			if item >= limit {
				$walking = False
			} else {
			}
			if $walking {
				$count = $count + 1
				$i = $i + 1
			} else {
			}
		}
		$count
	}

	until_done : List(U64) -> U64
	until_done = |items| {
		var $done = False
		var $i = 0.U64
		while !$done {
			if List.get(items, $i) ?? 0 == 0 {
				$done = True
			} else {
			}
			if $done {
			} else {
				$i = $i + 1
			}
		}
		$i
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
	## A number compared with a literal works like a `Bool`: every write in
	## the loop is a literal that fails the test.
	first_zero : List(U64) -> U64
	first_zero = |items| {
		var $walking = 1.U64
		var $i = 0.U64
		while $walking == 1 {
			if (List.get(items, $i) ?? 0) == 0 {
				$walking = 0
			} else {
			}
			if $walking == 1 {
				$i = $i + 1
			} else {
			}
		}
		$i
	}

	until_state : List(U64) -> U64
	until_state = |items| {
		var $state = 0.U8
		var $i = 0.U64
		while $state != 2 {
			if (List.get(items, $i) ?? 0) == 0 {
				$state = 2
			} else {
			}
			if $state != 2 {
				$i = $i + 1
			} else {
			}
		}
		$i
	}
}

expect FlagLoops.first_at_least([1, 5, 9, 2], 4) == 5
expect FlagLoops.first_at_least([1, 2], 4) == 4
expect FlagLoops.once(7) == 7
expect FlagLoops.halve_until(40, 1) == 3
expect FlagLoops.first_or_zero([8, 9]) == 8
expect FlagLoops.count_below([1, 2, 9, 1], 5) == 2
expect FlagLoops.until_done([3, 3, 0, 3]) == 2
expect FlagLoops.first_zero([3, 3, 0, 3]) == 2
expect FlagLoops.until_state([3, 0]) == 1
