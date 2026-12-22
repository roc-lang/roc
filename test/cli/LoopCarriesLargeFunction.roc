## Returns a function too large to inline, so a loop carries a reference to it
## and to the values it captures.
large : U64, Str -> (U64 -> U64)
large = |offset, label| {
	|n| {
		var $x = n
		$x = if $x % 2 == 0 {
			$x // 2 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 3 == 0 {
			$x // 3 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 4 == 0 {
			$x // 4 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 5 == 0 {
			$x // 5 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 6 == 0 {
			$x // 6 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 7 == 0 {
			$x // 7 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 8 == 0 {
			$x // 8 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 9 == 0 {
			$x // 9 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 10 == 0 {
			$x // 10 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 11 == 0 {
			$x // 11 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 12 == 0 {
			$x // 12 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 13 == 0 {
			$x // 13 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 14 == 0 {
			$x // 14 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 15 == 0 {
			$x // 15 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 16 == 0 {
			$x // 16 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 17 == 0 {
			$x // 17 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 18 == 0 {
			$x // 18 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 19 == 0 {
			$x // 19 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 20 == 0 {
			$x // 20 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 21 == 0 {
			$x // 21 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 22 == 0 {
			$x // 22 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 23 == 0 {
			$x // 23 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 24 == 0 {
			$x // 24 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 25 == 0 {
			$x // 25 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 26 == 0 {
			$x // 26 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 27 == 0 {
			$x // 27 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 28 == 0 {
			$x // 28 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 29 == 0 {
			$x // 29 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 30 == 0 {
			$x // 30 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x = if $x % 31 == 0 {
			$x // 31 + offset
		} else {
			$x * 3 + label.count_utf8_bytes()
		}
		$x % 1000
	}
}

in_record : U64, Str -> U64
in_record = |count, label| {
	var $state = { step: large(count, label), index: 0, total: 0 }
	while $state.index < count {
		step = $state.step
		$state = { ..$state, index: $state.index + 1, total: $state.total + step($state.index) }
	}
	$state.total
}

alone : U64, Str -> U64
alone = |count, label| {
	var $step = large(count, label)
	var $total = 0
	for index in 0..<count {
		$total = $total + $step(index)
		$step = |n| n + 1
	}
	$total
}

summed : U64, Str -> U64
summed = |count, label| (0..<count).iter().map(large(count, label)).fold(0, |total, n| total + n)

expect in_record(5, "a label") == summed(5, "a label")

expect alone(3, "a label") == large(3, "a label")(0) + 2 + 3
