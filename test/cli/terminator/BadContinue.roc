BadContinue :: [].{
	continue_before_growth : U64 -> List(U64)
	continue_before_growth = |n| {
		var $out = []
		while List.len($out) < n {
			if n == 3 {
				continue
			}
			$out = $out.append(1)
		}
		$out
	}

	continue_before_spending : U64 -> U64
	continue_before_spending = |n| {
		var $fuel = Fuel.from_u64(n)
		var $count = 0.U64
		while !$fuel.is_empty() {
			if $count == 3 {
				continue
			}
			$fuel = $fuel.decrement()
			$count = $count + 1
		}
		$count
	}

	continue_only : Bool -> U64
	continue_only = |again| {
		while again {
			continue
		}
		0
	}
}
