BadGrow :: [].{
	partial : Bool -> List(U8)
	partial = |grow| {
		var $out = []
		while $out.len() < 10 {
			if grow {
				$out = $out.append(1)
			}
		}
		$out
	}

	reset : U64 -> List(U8)
	reset = |n| {
		var $out = []
		while $out.len() < n {
			$out = $out.append(1)
			if $out.len() == 5 {
				$out = []
			}
		}
		$out
	}

	other : List(U8) -> List(U8)
	other = |start| {
		var $out = start
		while $out.len() < 10 {
			$out = if $out.is_empty() {
				start.append(1)
			} else {
				$out.append(2)
			}
		}
		$out
	}

	possibly_empty : U64 -> List(U8)
	possibly_empty = |count| {
		var $out = [1]
		while $out.len() < 10 {
			$out = match $out.append_range_within(0, count) {
				Ok(next) => next
				Err(_) => break
			}
		}
		$out
	}

	keep_on_error : U64 -> List(U8)
	keep_on_error = |count| {
		var $out = [1]
		while $out.len() < 10 {
			$out = match List.append_nonempty_range_within($out, 0, count) {
				Ok(next) => next
				Err(_) => $out
			}
		}
		$out
	}

	other_payload : U64 -> List(U8)
	other_payload = |count| {
		var $out = [1]
		while $out.len() < 10 {
			$out = match $out.append_nonempty_range_within(0, count) {
				Ok(_) => $out
				Err(_) => break
			}
		}
		$out
	}

	nested : U64 -> List(U8)
	nested = |n| {
		var $out = []
		while $out.len() < 10 {
			for _ in 0.U64..<n {
				$out = $out.append(1)
			}
		}
		$out
	}

	impostor : U64 -> List(U8)
	impostor = |n| {
		append = |list, _| list
		var $out = []
		while $out.len() < n {
			$out = append($out, 1)
		}
		$out
	}
}
