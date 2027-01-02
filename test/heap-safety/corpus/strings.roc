# Strings around and above the 23-byte inline limit, so both representations and
# the step between them are covered, with every byte in the checksum.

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

main! = |args| {
	# Reads the arguments so the work cannot be done at compile time.
	var $state = 20251 + (args.len() // 100)
	var $checksum = 0
	var $text = ""
	for _ in 0..<256 {
		$state = next($state)
		piece = Str.concat(Str.repeat("ab", pick($state, 24)), $state.to_str())
		$text = if (Str.count_utf8_bytes($text) > 400) piece else Str.concat($text, piece)
		$checksum = mix_str($checksum, piece)
		$checksum = mix_str($checksum, $text)
		parts = Str.split_on($text, "ba")
		if Str.join_with(parts, "ba") != $text {
			crash "splitting and joining changed the string"
		}
		for part in parts {
			$checksum = mix_str($checksum, part)
		}
	}

	echo!("strings checksum=${$checksum.to_str()}\n")
	Ok({})
}
