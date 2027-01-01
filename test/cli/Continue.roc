Continue := [].{
	evens_while : U64 -> List(U64)
	evens_while = |n| {
		var $i = 0.U64
		var $out = []
		while $i < n {
			$i = $i + 1
			if $i % 2 == 1 {
				continue
			} else {}
			$out = $out.append($i)
		}
		$out
	}

	skip_threes : List(U64) -> U64
	skip_threes = |xs| {
		var $sum = 0.U64
		for x in xs {
			if x % 3 == 0 {
				continue
			} else {}
			$sum = $sum + x
		}
		$sum
	}

	range_skip : U64 -> U64
	range_skip = |n| {
		var $sum = 0.U64
		for i in 0.U64..<n {
			if i == 2 {
				continue
			} else {}
			$sum = $sum + i
		}
		$sum
	}

	nested : U64 -> U64
	nested = |n| {
		var $count = 0.U64
		for i in 0.U64..<n {
			if i == 1 {
				continue
			} else {}
			for j in 0.U64..<n {
				if j == i {
					continue
				} else {}
				$count = $count + 1
			}
		}
		$count
	}

	forever_with_break : U64 -> U64
	forever_with_break = |limit| {
		var $i = 0.U64
		var $kept = 0.U64
		while True {
			$i = $i + 1
			if $i > limit {
				break
			} else {}
			match $i % 4 {
				0 => continue
				_ => {}
			}
			$kept = $kept + 1
		}
		$kept
	}

	grow_or_continue : U64 -> List(U64)
	grow_or_continue = |n| {
		var $out = []
		while List.len($out) < n {
			$out = $out.append(List.len($out))
			if List.len($out) % 2 == 0 {
				continue
			} else {}
			$out = $out.append(100)
		}
		$out
	}
}

expect Continue.evens_while(7) == [2, 4, 6]
expect Continue.skip_threes([1, 3, 4, 6, 9, 10]) == 15
expect Continue.range_skip(5) == 8
expect Continue.nested(3) == 4
expect Continue.forever_with_break(10) == 8
expect Continue.grow_or_continue(5) == [0, 100, 2, 100, 4, 100]
