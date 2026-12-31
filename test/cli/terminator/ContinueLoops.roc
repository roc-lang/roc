ContinueLoops :: [].{
	grow_then_continue : U64 -> List(U64)
	grow_then_continue = |n| {
		var $out = []
		while List.len($out) < n {
			$out = $out.append(List.len($out))
			if List.len($out) % 2 == 0 {
				continue
			}
			$out = $out.append(100)
		}
		$out
	}

	grow_in_each_branch : U64 -> List(U64)
	grow_in_each_branch = |n| {
		var $out = []
		while True {
			if List.len($out) >= n {
				break
			}
			if List.len($out) % 3 == 0 {
				$out = $out.append(0)
				continue
			}
			$out = $out.append(1)
		}
		$out
	}

	spend_then_continue : U64 -> U64
	spend_then_continue = |n| {
		var $fuel = Fuel.from_u64(n)
		var $odd = 0.U64
		while !$fuel.is_empty() {
			$fuel = $fuel.decrement()
			if $fuel.remaining() % 2 == 0 {
				continue
			}
			$odd = $odd + 1
		}
		$odd
	}

	skip_in_for : List(U64) -> U64
	skip_in_for = |items| {
		var $sum = 0.U64
		for item in items {
			if item == 2 {
				continue
			}
			$sum = $sum + item
		}
		$sum
	}
}

expect ContinueLoops.grow_then_continue(5) == [0, 100, 2, 100, 4, 100]
expect ContinueLoops.grow_in_each_branch(4) == [0, 1, 1, 0]
expect ContinueLoops.spend_then_continue(5) == 2
expect ContinueLoops.skip_in_for([1, 2, 3]) == 4
