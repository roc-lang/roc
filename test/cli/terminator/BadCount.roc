BadCount :: [].{
	maybe_zero : U64, U64 -> U64
	maybe_zero = |n, step| {
		var $i = 0.U64
		while $i < n {
			$i = $i + step
		}
		$i
	}

	both_ways : U64 -> U64
	both_ways = |n| {
		var $i = 5.U64
		while $i != n {
			$i = if $i < n {
				$i + 1
			} else {
				$i - 1
			}
		}
		$i
	}

	reset : U64 -> U64
	reset = |n| {
		var $i = 0.U64
		while $i < n {
			$i = $i + 1
			if $i == 3 {
				$i = 0
			}
		}
		$i
	}

	wrapping : U64 -> U64
	wrapping = |n| {
		var $i = 0.U64
		while $i != n {
			$i = $i.plus_wrap(2)
		}
		$i
	}

	one_branch : U64, Bool -> U64
	one_branch = |n, go| {
		var $i = 0.U64
		while $i < n {
			if go {
				$i = $i + 1
			}
		}
		$i
	}

	signed_amount : I64, I64 -> I64
	signed_amount = |n, step| {
		var $i = 0.I64
		while $i < n {
			$i = $i + step
		}
		$i
	}

	nested_only : U64 -> U64
	nested_only = |n| {
		var $i = 0.U64
		while $i < n {
			for _ in 0.U64..<n {
				$i = $i + 1
			}
		}
		$i
	}
}
