BadNested :: [].{
	## One `break` comes before the step.
	early_break : List(U64) -> U64
	early_break = |items| {
		var $i = 0.U64
		while $i < List.len(items) {
			while True {
				if List.get(items, $i) ?? 0 == 0 {
					break
				}
				$i = $i + 1
				break
			}
		}
		$i
	}

	## A nested loop with a condition may not run at all.
	may_not_run : List(U64), U64 -> U64
	may_not_run = |items, limit| {
		var $i = 0.U64
		while $i < List.len(items) {
			while limit > 3 {
				$i = $i + 1
				break
			}
		}
		$i
	}

	## The step belongs to a loop nested one level further in, whose `break`
	## leaves only that loop.
	inner_only : List(U64) -> U64
	inner_only = |items| {
		var $i = 0.U64
		while $i < List.len(items) {
			while True {
				for item in items {
					if item > 3 {
						$i = $i + 1
						break
					}
				}
				break
			}
		}
		$i
	}
}
