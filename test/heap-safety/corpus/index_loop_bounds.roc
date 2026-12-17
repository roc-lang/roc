# Reads and slices at, and one past, the ends of a list, from loops whose bounds
# an optimizer may use to drop a check.

# A linear congruential generator masked to 31 bits, so it cannot overflow.
# `pick` drops the low bits, which repeat with a short period.
next : U64 -> U64
next = |state| ((state * 1103515245) + 12345).bitwise_and(2147483647)

pick : U64, U64 -> U64
pick = |state, bound| (state // 1024) % bound

mix : U64, U64 -> U64
mix = |acc, n| ((acc * 131) + n).bitwise_and(281474976710655)

main! = |args| {
	# Reads the arguments so the work cannot be done at compile time.
	var $state = 20251 + (args.len() // 100)
	var $checksum = 0
	for len in [0, 1, 2, 7, 8, 9, 255, 256, 257] {
		var $items = []
		for _ in 0..<len {
			$state = next($state)
			$items = List.append($items, pick($state, 100000))
		}
		items = $items
		for i in 0..<(len + 2) {
			value = match List.get(items, i) {
				Ok(found) => found
				Err(_) => 100000
			}
			if (i < len and value == 100000) or (i >= len and value != 100000) {
				crash "a read was in bounds when it should not be, or the reverse"
			}
			$checksum = mix($checksum, value)
			tail = List.sublist(items, { start: i, len: 3 })
			expected_len = if (i >= len) 0 else if (len - i < 3) len - i else 3
			if List.len(tail) != expected_len {
				crash "a slice has the wrong length"
			}
			$checksum = tail.fold(mix($checksum, List.len(tail)), mix)
		}
	}

	echo!("index_loop_bounds checksum=${$checksum.to_str()}\n")
	Ok({})
}
