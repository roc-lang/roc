SharedLoops :: [].{
	## Each round either passes one item or records one, and neither the
	## cursor nor the list ever moves back.
	evens : List(U64) -> List(U64)
	evens = |items| {
		var $i = 0.U64
		var $out = []
		var $going = True
		while $going {
			match List.get(items, $i) {
				Ok(item) => if item % 2 == 0 and List.len($out) < $i {
					$out = List.append($out, item)
				} else {
					$i = $i + 1
				}
				Err(_) => {
					$going = False
				}
			}
		}
		$out
	}

	## One counter rises and the other falls.
	meet : U64, U64 -> U64
	meet = |low, high| {
		var $low = low
		var $high = high
		while $low < $high {
			if ($high - $low) % 2 == 0 {
				$low = $low + 1
			} else {
				$high = $high - 1
			}
		}
		$low
	}

	## A step of any size keeps the cursor from moving back, and the rounds
	## that take one also append.
	spans : List(U64) -> List(U64)
	spans = |lengths| {
		var $at = 0.U64
		var $seen = []
		while $at < List.len(lengths) {
			length = List.get(lengths, $at) ?? 0
			if length == 0 {
				$at = $at + 1
			} else {
				$seen = List.append($seen, length)
				$at = $at + length
			}
		}
		$seen
	}
}

expect SharedLoops.evens([1, 4, 6, 7]) == [4, 6]
expect SharedLoops.meet(2, 9) == 5
expect SharedLoops.spans([2, 0, 1, 5]) == [2, 1, 5]
