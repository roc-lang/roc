Loops :: [].{
	count : U64 -> U64
	count = |n| {
		var $i = n
		while $i > 0 {
			$i = $i.minus_wrap(1)
		}
		$i
	}

	stop : () -> {}
	stop = || {
		while True {
			break
		}
	}

	forever : () -> U64
	forever = || {
		while True {}
	}
}
