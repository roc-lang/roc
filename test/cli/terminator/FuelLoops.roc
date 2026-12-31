FuelLoops :: [].{
	count : U64, Bool -> U64
	count = |n, fast| {
		var $fuel = Fuel.from_u64(n)
		var $count = 0.U64
		while !$fuel.is_empty() and $count < 100 {
			$fuel = if fast {
				$fuel.consume_at_least_one(3)
			} else {
				$fuel.decrement()
			}
			$count = $count + 1
		}
		$count
	}

	scan : List(U64) -> U64
	scan = |items| {
		var $steps = Fuel.from_u64(items.len())
		while !Fuel.is_empty($steps) {
			match items.get($steps.remaining() - 1) {
				Ok(0) => break
				Ok(1) => {
					$steps = $steps.decrement()
				}
				Ok(n) => {
					$steps = $steps.consume(n).decrement()
				}
				Err(_) => return 0
			}
		}
		$steps.remaining()
	}

	deduct : U64, Bool -> U64
	deduct = |n, spend_more| {
		var $fuel = Fuel.from_u64(n)
		var $rounds = 0.U64
		while $rounds < 20 and !$fuel.is_empty() {
			$fuel = match spend_more {
				True => $fuel.consume_at_least_one(2)
				False => $fuel.decrement()
			}
			$rounds = $rounds + 1
		}
		$rounds
	}
}

expect FuelLoops.count(10, True) == 4

expect FuelLoops.count(0, False) == 0

expect FuelLoops.count(101, False) == 100

expect FuelLoops.scan([1, 0, 1]) == 2

expect FuelLoops.deduct(9, True) == 5

expect Fuel.from_u64(1).consume(0).remaining() == 1

expect Fuel.from_u64(1).consume_at_least_one(0).is_empty()

expect Fuel.decrement(Fuel.from_u64(U64.highest).consume(U64.highest)).is_empty()
