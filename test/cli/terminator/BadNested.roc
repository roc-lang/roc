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

	## The flag's first value is computed, so the nested loop may not run.
	computed_flag : List(U64), U64 -> U64
	computed_flag = |items, limit| {
		var $i = 0.U64
		while $i < List.len(items) {
			var $going = limit > 3
			while $going {
				$i = $i + 1
				$going = False
			}
		}
		$i
	}

	## The flag is declared with a value that fails the test.
	starts_failed : List(U64) -> U64
	starts_failed = |items| {
		var $i = 0.U64
		while $i < List.len(items) {
			var $going = 0.U64
			while $going == 1 {
				$i = $i + 1
				$going = 0
			}
		}
		$i
	}

	## Something runs between the declaration and the nested loop.
	not_adjacent : List(U64) -> U64
	not_adjacent = |items| {
		var $i = 0.U64
		var $seen = 0.U64
		while $i < List.len(items) {
			var $going = True
			$seen = $seen.plus_wrap(1)
			while $going {
				$i = $i + 1
				$going = False
			}
		}
		$i + $seen
	}

	## One pass through the nested loop can end it without a step.
	pass_without_step : List(U64) -> U64
	pass_without_step = |items| {
		var $i = 0.U64
		while $i < List.len(items) {
			var $going = True
			while $going {
				if (List.get(items, $i) ?? 0) == 0 {
					$going = False
				} else {
					$i = $i + 1
				}
			}
		}
		$i
	}
}
