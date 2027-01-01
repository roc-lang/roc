BadShared :: [].{
	## The list is emptied on one path, so its appends bound nothing.
	resets : List(U64) -> U64
	resets = |items| {
		var $i = 0.U64
		var $out = []
		while $i < List.len(items) {
			if List.len($out) < 3 {
				$out = List.append($out, $i)
			} else if List.len($out) == 3 {
				$out = []
			} else {
				$i = $i + 1
			}
		}
		$i
	}

	## The cursor wraps on one path, so its checked steps bound nothing.
	wraps : List(U64) -> U64
	wraps = |items| {
		var $i = 0.U64
		var $out = []
		while $i < List.len(items) {
			if List.len($out) < 3 {
				$out = List.append($out, $i)
				$i = $i.plus_wrap(1)
			} else {
				$i = $i + 1
			}
		}
		$i
	}

	## One path changes neither variable.
	idles : List(U64) -> U64
	idles = |items| {
		var $i = 0.U64
		var $out = []
		while $i < List.len(items) {
			if List.len($out) < 3 {
				$out = List.append($out, $i)
			} else if List.len(items) > 9 {
				$i = $i + 1
			} else {
			}
		}
		$i
	}
}
