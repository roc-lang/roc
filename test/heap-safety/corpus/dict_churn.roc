# Dict insert and remove churn over a small key space, with heap-allocated keys
# and values. The entries are sorted before they are summed, so the checksum does
# not depend on the order the dict stores them in.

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
	var $dict = Dict.empty()
	for _ in 0..<1024 {
		$state = next($state)
		id = 1000 + pick($state, 97)
		key = "a key too long to store inline: ${id.to_str()}"
		$state = next($state)
		$dict = if pick($state, 5) < 2 {
			Dict.remove($dict, key)
		} else {
			Dict.insert($dict, key, (id, "a value too long to store inline: ${$state.to_str()}"))
		}
	}

	entries = List.sort_with(Dict.to_list($dict), |a, b| a.1.0.order_relative_to(b.1.0))
	if Dict.len($dict) != List.len(entries) {
		crash "the dict's length is not its number of entries"
	}
	var $checksum = 0
	for (key, (id, value)) in entries {
		if key != "a key too long to store inline: ${id.to_str()}" {
			crash "a key is stored with another key's value"
		}
		$checksum = mix_str(mix(mix_str($checksum, key), id), value)
	}

	echo!("dict_churn len=${Dict.len($dict).to_str()} checksum=${$checksum.to_str()}\n")
	Ok({})
}
