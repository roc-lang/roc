# `List.append_sublist` where the destination and the source are views into one
# allocation, at random starts and lengths. Every other round both views start at
# the same item, so only their lengths tell them apart. The list they view is
# built for the round and not used again, so the call can release its allocation.
# Each result is checked against one built item by item from another list.
# https://github.com/roc-lang/roc/issues/13882

next : U64 -> U64
next = |state| ((state * 1103515245) + 12345).bitwise_and(2147483647)

pick : U64, U64 -> U64
pick = |state, bound| (state // 1024) % bound

mix : U64, U64 -> U64
mix = |acc, n| ((acc * 131) + n).bitwise_and(281474976710655)

mix_items : U64, List(U64) -> U64
mix_items = |acc, items| items.fold(acc, |inner, item| mix(inner, item))

heap_str : U64 -> Str
heap_str = |n| "heap string number ${n.to_str()} padded out"

# The items of `list` in the window, copied one at a time into `into`.
copy_window : List(a), List(a), { start : U64, len : U64 } -> List(a)
copy_window = |into, list, { start, len }| {
	var $out = into
	for i in start..<(start + len) {
		match list.get(i) {
			Ok(item) => {
				$out = $out.append(item)
			}
			Err(_) => {}
		}
	}
	$out
}

main! = |args| {
	# Reads the arguments so the work cannot be done at compile time.
	var $state = 13882 + (args.len() // 100)
	var $numbers = []
	for _ in 0..<256 {
		$state = next($state)
		$numbers = $numbers.append($state)
	}
	numbers = $numbers
	strs = numbers.map(heap_str)
	original_checksum = mix_items(0, numbers)

	var $checksum = original_checksum
	for round in 0..<200 {
		$state = next($state)
		dest = { start: pick($state, 200), len: 1 + pick(next($state), 40) }
		$state = next(next($state))
		source_start = if round % 2 == 0 {
			dest.start
		} else {
			pick($state, 200)
		}
		source = { start: source_start, len: 1 + pick(next($state), 40) }
		$state = next(next($state))
		range = { start: pick($state, source.len), len: pick(next($state), 40) }
		$state = next(next($state))
		wanted = { start: source.start + range.start, len: range.len.min(source.len - range.start) }

		viewed = copy_window([], numbers, { start: 0, len: 256 })
		joined = viewed.sublist(dest).append_sublist(viewed.sublist(source), range)
		if joined != copy_window(copy_window([], numbers, dest), numbers, wanted) {
			crash "append_sublist copied the wrong numbers"
		}
		$checksum = mix_items($checksum, joined)

		viewed_strs = copy_window([], strs, { start: 0, len: 256 })
		joined_strs = viewed_strs.sublist(dest).append_sublist(viewed_strs.sublist(source), range)
		if joined_strs != copy_window(copy_window([], strs, dest), strs, wanted) {
			crash "append_sublist copied the wrong strings"
		}
	}

	if mix_items(0, numbers) != original_checksum or strs != numbers.map(heap_str) {
		crash "the original list changed"
	}
	echo!("append_sublist_shared checksum=${$checksum.to_str()} original=${original_checksum.to_str()}\n")
	Ok({})
}
