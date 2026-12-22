## Too large to inline, so a loop carries a reference to it.
large : U64 -> U64
large = |n| {
	var $x = n
	$x = if $x % 2 == 0 { $x // 2 + 0 } else { $x * 3 + 0 }
	$x = if $x % 3 == 0 { $x // 3 + 1 } else { $x * 3 + 1 }
	$x = if $x % 4 == 0 { $x // 4 + 2 } else { $x * 3 + 2 }
	$x = if $x % 5 == 0 { $x // 5 + 3 } else { $x * 3 + 3 }
	$x = if $x % 6 == 0 { $x // 6 + 4 } else { $x * 3 + 4 }
	$x = if $x % 7 == 0 { $x // 7 + 5 } else { $x * 3 + 5 }
	$x = if $x % 8 == 0 { $x // 8 + 6 } else { $x * 3 + 6 }
	$x = if $x % 9 == 0 { $x // 9 + 7 } else { $x * 3 + 7 }
	$x = if $x % 10 == 0 { $x // 10 + 8 } else { $x * 3 + 8 }
	$x = if $x % 11 == 0 { $x // 11 + 9 } else { $x * 3 + 9 }
	$x = if $x % 12 == 0 { $x // 12 + 10 } else { $x * 3 + 10 }
	$x = if $x % 13 == 0 { $x // 13 + 11 } else { $x * 3 + 11 }
	$x = if $x % 14 == 0 { $x // 14 + 12 } else { $x * 3 + 12 }
	$x = if $x % 15 == 0 { $x // 15 + 13 } else { $x * 3 + 13 }
	$x = if $x % 16 == 0 { $x // 16 + 14 } else { $x * 3 + 14 }
	$x = if $x % 17 == 0 { $x // 17 + 15 } else { $x * 3 + 15 }
	$x = if $x % 18 == 0 { $x // 18 + 16 } else { $x * 3 + 16 }
	$x = if $x % 19 == 0 { $x // 19 + 17 } else { $x * 3 + 17 }
	$x = if $x % 20 == 0 { $x // 20 + 18 } else { $x * 3 + 18 }
	$x = if $x % 21 == 0 { $x // 21 + 19 } else { $x * 3 + 19 }
	$x = if $x % 22 == 0 { $x // 22 + 20 } else { $x * 3 + 20 }
	$x = if $x % 23 == 0 { $x // 23 + 21 } else { $x * 3 + 21 }
	$x = if $x % 24 == 0 { $x // 24 + 22 } else { $x * 3 + 22 }
	$x = if $x % 25 == 0 { $x // 25 + 23 } else { $x * 3 + 23 }
	$x = if $x % 26 == 0 { $x // 26 + 24 } else { $x * 3 + 24 }
	$x = if $x % 27 == 0 { $x // 27 + 25 } else { $x * 3 + 25 }
	$x = if $x % 28 == 0 { $x // 28 + 26 } else { $x * 3 + 26 }
	$x = if $x % 29 == 0 { $x // 29 + 27 } else { $x * 3 + 27 }
	$x = if $x % 30 == 0 { $x // 30 + 28 } else { $x * 3 + 28 }
	$x = if $x % 31 == 0 { $x // 31 + 29 } else { $x * 3 + 29 }
	$x % 1000
}

small : U64 -> U64
small = |n| n + 1

in_record : U64 -> U64
in_record = |count| {
	var $state = { step: large, index: 0, total: 0 }
	while $state.index < count {
		step = $state.step
		$state = { ..$state, index: $state.index + 1, total: $state.total + step($state.index) }
	}
	$state.total
}

alone : U64 -> U64
alone = |count| {
	var $step = large
	var $total = 0
	for index in 0..<count {
		$total = $total + $step(index)
		$step = small
	}
	$total
}

summed : U64 -> U64
summed = |count| (0..<count).iter().map(large).fold(0, |total, n| total + n)

expect in_record(5) == summed(5)
expect alone(3) == large(0) + small(1) + small(2)
