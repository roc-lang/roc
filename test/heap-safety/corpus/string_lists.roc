# Lists of heap-allocated strings, so every copy, slice, overwrite and drop also
# moves element refcounts. The original must be unchanged at the end.

# A linear congruential generator masked to 31 bits, so it cannot overflow.
# `pick` drops the low bits, which repeat with a short period.
next : U64 -> U64
next = |state| ((state * 1103515245) + 12345).bitwise_and(2147483647)

pick : U64, U64 -> U64
pick = |state, bound| (state // 1024) % bound

mix : U64, U64 -> U64
mix = |acc, n| ((acc * 131) + n).bitwise_and(281474976710655)

mix_str : U64, Str -> U64
mix_str = |acc, text| Str.to_utf8(text).fold(acc, |inner, byte| mix(inner, byte.to_u64()))

mix_strs : U64, List(Str) -> U64
mix_strs = |acc, items| items.fold(acc, mix_str)

main! = |args| {
	# Reads the arguments so the work cannot be done at compile time.
	var $state = 20251 + (args.len() // 100)
	var $items = []
	for _ in 0..<96 {
		$state = next($state)
		$items = List.append($items, "a string too long to store inline: ${$state.to_str()}")
	}
	original = $items

	original_checksum = mix_strs(0, original)
	var $checksum = original_checksum
	for _ in 0..<48 {
		$state = next($state)
		start = pick($state, 96)
		$state = next($state)
		slice = List.sublist(original, { start, len: pick($state, 32) })
		replaced = List.set(slice, 0, Str.join_with(slice, "|")) ?? []
		$checksum = mix_strs($checksum, List.concat(replaced, slice))
		$checksum = mix_strs($checksum, List.keep_if(slice, |text| Str.count_utf8_bytes(text) % 2 == 0))
	}

	if mix_strs(0, original) != original_checksum {
		crash "the original list changed"
	}
	echo!("string_lists checksum=${$checksum.to_str()} original=${original_checksum.to_str()}\n")
	Ok({})
}
