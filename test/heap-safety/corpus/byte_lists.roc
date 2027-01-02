# Byte lists: append growth, concat, set on a shared list, and slices, with every
# byte of each result in the checksum. The original must be unchanged at the end.

# A linear congruential generator masked to 31 bits, so it cannot overflow.
# `pick` drops the low bits, which repeat with a short period.
next : U64 -> U64
next = |state| ((state * 1103515245) + 12345).bitwise_and(2147483647)

pick : U64, U64 -> U64
pick = |state, bound| (state // 1024) % bound

mix : U64, U64 -> U64
mix = |acc, n| ((acc * 131) + n).bitwise_and(281474976710655)

mix_bytes : U64, List(U8) -> U64
mix_bytes = |acc, bytes| bytes.fold(acc, |inner, byte| mix(inner, byte.to_u64()))

main! = |args| {
	# Reads the arguments so the work cannot be done at compile time.
	var $state = 20251 + (args.len() // 100)
	var $bytes = []
	for _ in 0..<2048 {
		$state = next($state)
		$bytes = List.append($bytes, pick($state, 256).to_u8_wrap())
	}
	original = $bytes

	original_checksum = mix_bytes(0, original)
	var $checksum = original_checksum
	for _ in 0..<64 {
		$state = next($state)
		start = pick($state, 2048)
		$state = next($state)
		slice = List.sublist(original, { start, len: pick($state, 256) })
		grown = List.append(List.concat(slice, slice), 7)
		$checksum = mix_bytes($checksum, grown)
		$checksum = mix_bytes($checksum, List.set(slice, 0, 9) ?? [])
	}

	if mix_bytes(0, original) != original_checksum {
		crash "the original list changed"
	}
	echo!("byte_lists checksum=${$checksum.to_str()} original=${original_checksum.to_str()}\n")
	Ok({})
}
