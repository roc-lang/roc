import NumText

JsonGrammar :: {}.{
	is_ws : U8 -> Bool
	is_ws = |b| b == ' ' or b == '\t' or b == '\n' or b == '\r'

	## End of `D+` at `i`, or `i` when there is no digit.
	digits_end : List(U8), U64 -> U64
	digits_end = |bytes, i| {
		var $j = i
		while NumText.is_digit(NumText.at(bytes, $j)) and $j < bytes.len() {
			$j = $j + 1
		}
		$j
	}

	## JSON number grammar, written from RFC 8259. `family` is `UnsignedInt`,
	## `SignedInt`, or `Number`.
	is_json_literal : List(U8), [UnsignedInt, SignedInt, Number] -> Bool
	is_json_literal = |bytes, family| {
		n = bytes.len()
		at = |i| NumText.at(bytes, i)
		start = if (at(0) == '-') 1 else 0
		if start == 1 and family == UnsignedInt {
			return Bool.False
		}
		int_end = if at(start) == '0' and start < n {
			start + 1
		} else if at(start) >= '1' and at(start) <= '9' {
			digits_end(bytes, start)
		} else {
			return Bool.False
		}
		if family != Number {
			return int_end == n
		}
		frac_end = if at(int_end) == '.' and int_end < n {
			e = digits_end(bytes, int_end + 1)
			if e == int_end + 1 {
				return Bool.False
			}
			e
		} else {
			int_end
		}
		exp_end = if (at(frac_end) == 'e' or at(frac_end) == 'E') and frac_end < n {
			sign = if (at(frac_end + 1) == '+' or at(frac_end + 1) == '-') 1 else 0
			e = digits_end(bytes, frac_end + 1 + sign)
			if e == frac_end + 1 + sign {
				return Bool.False
			}
			e
		} else {
			frac_end
		}
		exp_end == n
	}

	## Trim JSON whitespace from both ends.
	core : List(U8) -> List(U8)
	core = |bytes| {
		var $start = 0
		while $start < bytes.len() and is_ws(NumText.at(bytes, $start)) {
			$start = $start + 1
		}
		var $end = bytes.len()
		while $end > $start and is_ws(NumText.at(bytes, $end - 1)) {
			$end = $end - 1
		}
		bytes.sublist({ start: $start, len: $end - $start })
	}
}
