NestedLoops :: [].{
	## Each round of the outer loop passes at least one item before the nested
	## loop can end, so `$i` rises on every round.
	runs : List(U64) -> U64
	runs = |items| {
		var $i = 0.U64
		var $runs = 0.U64
		while $i < List.len(items) {
			first = List.get(items, $i) ?? 0
			while True {
				$i = $i + 1
				match List.get(items, $i) {
					Ok(item) => if item != first {
						break
					}
					Err(_) => break
				}
			}
			$runs = $runs + 1
		}
		$runs
	}

	## Nothing follows a nested loop that only returns.
	first_big : List(U64), U64 -> U64
	first_big = |items, limit| {
		var $i = 0.U64
		while $i < List.len(items) {
			while True {
				item = List.get(items, $i) ?? limit
				if item >= limit {
					return item
				}
				$i = $i + 1
			}
		}
		limit
	}

	pairs : U64 -> List(U64)
	pairs = |count| {
		var $out = []
		while List.len($out) < count {
			var $tries = 0.U64
			while True {
				$tries = $tries + 1
				if $tries % 2 == 0 {
					$out = List.append($out, $tries)
					break
				}
			}
		}
		$out
	}
	## The flag was just declared `True`, so the nested loop runs, and every
	## pass through it moves `$i`.
	runs_by_flag : List(U64) -> U64
	runs_by_flag = |items| {
		var $i = 0.U64
		var $runs = 0.U64
		while $i < List.len(items) {
			first = List.get(items, $i) ?? 0
			var $same = True
			while $same {
				$i = $i + 1
				if (List.get(items, $i) ?? first + 1) != first {
					$same = False
				} else {
				}
			}
			$runs = $runs.plus_wrap(1)
		}
		$runs
	}

	## The same with a number for a flag and a second variable in the test.
	runs_by_number : List(U64) -> U64
	runs_by_number = |items| {
		var $i = 0.U64
		var $runs = 0.U64
		while $i < List.len(items) {
			first = List.get(items, $i) ?? 0
			var $same = 1.U64
			var $stopped = False
			while $same == 1 and !$stopped {
				$i = $i + 1
				if (List.get(items, $i) ?? first + 1) != first {
					$same = 0
				} else {
				}
			}
			$runs = $runs.plus_wrap(1)
		}
		$runs
	}
}

expect NestedLoops.runs([1, 1, 2, 2, 2, 3]) == 3
expect NestedLoops.runs([]) == 0
expect NestedLoops.first_big([1, 2, 9, 4], 5) == 9
expect NestedLoops.pairs(2) == [2, 2]
expect NestedLoops.runs_by_flag([1, 1, 2, 2, 2, 3]) == 3
expect NestedLoops.runs_by_number([1, 1, 2, 2, 2, 3]) == 3
