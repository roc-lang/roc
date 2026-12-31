Loops :: [].{
	count : U64 -> U64
	count = |n| {
		var $i = n
		while $i > 0 {
			$i = $i.minus_wrap(1)
		}
		$i
	}

	stop : U64 -> {}
	stop = |n| {
		while True {
			if n > 3 {
				break
			} else {
			}
		}
	}

	forever : () -> U64
	forever = || {
		while True {}
	}
}
