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
}

expect NestedLoops.runs([1, 1, 2, 2, 2, 3]) == 3
expect NestedLoops.runs([]) == 0
expect NestedLoops.first_big([1, 2, 9, 4], 5) == 9
expect NestedLoops.pairs(2) == [2, 2]
