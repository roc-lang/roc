BadFuel :: [].{
	reset : U64 -> {}
	reset = |n| {
		var $fuel = Fuel.from_u64(n)
		while !$fuel.is_empty() {
			$fuel = Fuel.from_u64(n)
		}
	}

	reuse : U64 -> {}
	reuse = |n| {
		original = Fuel.from_u64(n)
		var $fuel = original
		while !$fuel.is_empty() {
			$fuel = original.decrement()
		}
	}

	partial : U64, Bool -> {}
	partial = |n, spend| {
		var $fuel = Fuel.from_u64(n)
		while !$fuel.is_empty() {
			if spend {
				$fuel = $fuel.decrement()
			}
		}
	}

	zero : U64 -> {}
	zero = |n| {
		var $fuel = Fuel.from_u64(n)
		while !$fuel.is_empty() {
			$fuel = $fuel.consume(0)
		}
	}

	nested : U64 -> {}
	nested = |n| {
		var $fuel = Fuel.from_u64(n)
		while !$fuel.is_empty() {
			for _ in 0.U64..<n {
				break
			}
		}
	}

	replenish : U64 -> {}
	replenish = |n| {
		var $fuel = Fuel.from_u64(n)
		while !$fuel.is_empty() {
			$fuel = $fuel.decrement()
			for _ in 0.U64..<n {
				$fuel = Fuel.from_u64(n)
			}
		}
	}

	disjunction : U64, Bool -> {}
	disjunction = |n, more| {
		var $fuel = Fuel.from_u64(n)
		while !$fuel.is_empty() or more {
			$fuel = $fuel.decrement()
		}
	}

	stale : U64 -> {}
	stale = |n| {
		var $fuel = Fuel.from_u64(n)
		while !$fuel.is_empty() {
			$fuel = $fuel.consume(
				{
					$fuel = $fuel.decrement()
					0
				},
			)
		}
	}

	impostor : Pretend -> {}
	impostor = |start| {
		var $fuel = start
		while !$fuel.is_empty() {
			$fuel = $fuel.decrement()
		}
	}
}

Pretend := [Full].{
	is_empty : Pretend -> Bool
	is_empty = |_| False

	decrement : Pretend -> Pretend
	decrement = |x| x
}
