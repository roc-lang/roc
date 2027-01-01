BadWrap :: [].{
	## A step of two can pass over the tested value.
	by_two : U32 -> U64
	by_two = |depth| {
		var $depth = depth
		var $count = 0.U64
		while True {
			$count = $count.plus_wrap(1)
			$depth = $depth.minus_wrap(2)
			if $depth == 0 {
				break
			}
		}
		$count
	}

	## Something runs between the step and the test.
	late_test : U32 -> U64
	late_test = |depth| {
		var $depth = depth
		var $count = 0.U64
		while True {
			$depth = $depth.minus_wrap(1)
			$count = $count.plus_wrap(1)
			if $depth == 0 {
				break
			}
		}
		$count
	}

	## The tested value is bound inside the loop and can keep moving away.
	moving_target : U32 -> U64
	moving_target = |depth| {
		var $depth = depth
		var $count = 0.U64
		while True {
			$count = $count.plus_wrap(1)
			target = $count.to_u32_wrap()
			$depth = $depth.minus_wrap(1)
			if $depth == target {
				break
			}
		}
		$count
	}

	## Reaching the tested value does not leave the loop.
	stays : U32 -> U64
	stays = |depth| {
		var $depth = depth
		var $count = 0.U64
		while True {
			$depth = $depth.minus_wrap(1)
			if $depth == 0 {
				$count = $count.plus_wrap(1)
			}
		}
		$count
	}

	## A variable that moves both ways can avoid the tested value forever.
	both_ways : U32 -> U64
	both_ways = |depth| {
		var $depth = depth
		var $count = 0.U64
		while True {
			$count = $count.plus_wrap(1)
			if $count % 2 == 0 {
				$depth = $depth.minus_wrap(1)
				if $depth == 0 {
					break
				}
			} else {
				$depth = $depth.plus_wrap(1)
				if $depth == 0 {
					break
				}
			}
		}
		$count
	}

	## The test leaves only the nested loop.
	nested_only : U32 -> U64
	nested_only = |depth| {
		var $depth = depth
		var $count = 0.U64
		while True {
			while True {
				$depth = $depth.minus_wrap(1)
				if $depth == 0 {
					break
				}
			}
			$count = $count.plus_wrap(1)
		}
		$count
	}

	## Only a test for equality is recognized.
	ordered : U32 -> U64
	ordered = |depth| {
		var $depth = depth
		var $count = 0.U64
		while True {
			$count = $count.plus_wrap(1)
			$depth = $depth.minus_wrap(1)
			if $depth < 3 {
				break
			}
		}
		$count
	}
}
