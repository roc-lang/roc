WrapLoops :: [].{
	## The countdown wraps, but the test right after each step ends the loop
	## when it reaches zero, and it reaches every value on the way round.
	halvings : U64, U32 -> U64
	halvings = |start, depth| {
		var $n = start
		var $depth = depth
		var $count = 0.U64
		while True {
			$n = $n // 2
			$count = $count.plus_wrap(1)
			$depth = $depth.minus_wrap(1)
			if $n == 0 or $depth == 0 {
				break
			}
		}
		$count
	}

	## The target is bound outside the loop, so it is the same on every pass.
	climb : U8 -> U64
	climb = |target| {
		var $at = 0.U8
		var $steps = 0.U64
		var $going = True
		while $going {
			$steps = $steps.plus_wrap(1)
			$at = $at.plus_wrap(1)
			if $at == target {
				$going = False
			} else {
			}
		}
		$steps
	}
}

expect WrapLoops.halvings(1000, 3) == 3
expect WrapLoops.halvings(4, 100) == 3
expect WrapLoops.climb(3) == 3
expect WrapLoops.climb(0) == 256
