GrowLoops :: [].{
	repeat : U64, U8 -> List(U8)
	repeat = |n, byte| {
		var $out = []
		while $out.len() < n {
			$out = $out.append(byte)
		}
		$out
	}

	branches : List(U8) -> List(U8)
	branches = |input| {
		var $out = []
		var $i = 0.U64
		while $i < input.len() {
			$out = match input.get($i) {
				Ok(0) => List.append($out, 0)
				Ok(n) => $out.append(n).append(n)
				Err(_) => return $out
			}
			$i = $i + 1
		}
		$out
	}

	until_zero : List(U8) -> List(U8)
	until_zero = |input| {
		var $out = []
		while True {
			match input.get($out.len()) {
				Ok(0) => break
				Ok(n) => {
					$out = $out.append(n)
				}
				Err(_) => break
			}
		}
		$out
	}

	copy_back : List(U8), U64, U64 -> List(U8)
	copy_back = |start, back, count| {
		var $out = start
		while $out.len() < 20 {
			$out = match List.append_nonempty_range_within($out, $out.len() - back, count) {
				Ok(next) => next
				Err(_) => return $out
			}
		}
		$out
	}

	copy_or_crash : List(U8), U64, U64 -> List(U8)
	copy_or_crash = |start, back, count| {
		var $out = start
		while $out.len() < 20 {
			$out = match $out.append_nonempty_range_within($out.len() - back, count) {
				Ok(next) => next
				Err(EmptyRange) => break
				Err(OutOfBounds) => crash "the distance is past the start"
			}
		}
		$out
	}
}

expect GrowLoops.repeat(3, 7) == [7, 7, 7]

expect GrowLoops.branches([0, 2]) == [0, 2, 2]

expect GrowLoops.until_zero([1, 2, 0, 3]) == [1, 2]

expect GrowLoops.copy_back([1, 2], 2, 4).len() == 22

expect GrowLoops.copy_back([1, 2], 2, 0) == [1, 2]

expect GrowLoops.copy_back([1, 2], 0, 1) == [1, 2]

expect GrowLoops.copy_or_crash([5], 1, 8) == List.repeat(5, 25)

expect GrowLoops.copy_or_crash([5], 1, 0) == [5]
