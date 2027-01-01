BadFlag :: [].{
	set_back : U64 -> U64
	set_back = |n| {
		var $going = True
		var $seen = 0.U64
		while $going {
			if $seen == n {
				$going = False
			} else {
				$going = True
			}
		}
		$seen
	}

	computed : U64 -> U64
	computed = |n| {
		var $going = True
		while $going {
			$going = n > 3
		}
		n
	}

	some_path_idles : U64 -> U64
	some_path_idles = |n| {
		var $going = True
		while $going {
			if n > 3 {
				$going = False
			} else {
			}
		}
		n
	}

	either_condition : U64 -> U64
	either_condition = |n| {
		var $going = True
		while $going or n > 3 {
			$going = False
		}
		n
	}

	passing_value : U64 -> U64
	passing_value = |n| {
		var $done = False
		while !$done {
			$done = False
		}
		n
	}

	## The idle side is the one where the flag still passes.
	idles_while_set : U64 -> U64
	idles_while_set = |n| {
		var $going = True
		var $seen = 0.U64
		while $going {
			if n > 3 {
				$going = False
			} else {
			}
			if $going {
			} else {
				$seen = $seen + 1
			}
		}
		$seen
	}

	## Two is not the value the condition waits for, so the loop goes on.
	other_value : U64 -> U64
	other_value = |n| {
		var $state = 0.U64
		while $state != 1 {
			$state = 2
		}
		n
	}

	## The compared value is not a literal.
	against_name : U64 -> U64
	against_name = |n| {
		var $state = 0.U64
		while $state != n {
			$state = 1
		}
		n
	}

	## Knowing the flag is not two says nothing about whether it is one.
	idles_on_other_test : U64 -> U64
	idles_on_other_test = |n| {
		var $going = 1.U64
		var $seen = 0.U64
		while $going == 1 {
			if n > 3 {
				$going = 0
			} else {
			}
			if $going != 2 {
			} else {
				$seen = $seen + 1
			}
		}
		$seen
	}
}
