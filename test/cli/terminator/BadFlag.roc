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
}
