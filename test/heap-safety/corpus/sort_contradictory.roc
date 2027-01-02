# Sorting with comparators that contradict themselves. No order is correct, so
# each result is checked only for what every order must keep: the length, sum
# and sum of squares of the input. A sort that trusts its comparator for bounds
# reads past the list.

# A linear congruential generator masked to 31 bits, so it cannot overflow.
# `pick` drops the low bits, which repeat with a short period.
next : U64 -> U64
next = |state| ((state * 1103515245) + 12345).bitwise_and(2147483647)

pick : U64, U64 -> U64
pick = |state, bound| (state // 1024) % bound

mix : U64, U64 -> U64
mix = |acc, n| ((acc * 131) + n).bitwise_and(281474976710655)

# Sums that do not depend on order.
summary : List(U64) -> Str
summary = |items| {
	sum = items.fold(0, |acc, n| acc + n)
	squares = items.fold(0, |acc, n| acc + n * n)
	"${List.len(items).to_str()}/${sum.to_str()}/${squares.to_str()}"
}

byte_sum : List(Str) -> U64
byte_sum = |texts| texts.fold(0, |acc, text| Str.to_utf8(text).fold(acc, |inner, byte| inner + byte.to_u64()))

main! = |args| {
	# Reads the arguments so the work cannot be done at compile time.
	var $state = 20251 + (args.len() // 100)
	for len in [2, 3, 17, 64, 257, 1000] {
		var $items = []
		for _ in 0..<len {
			$state = next($state)
			$items = List.append($items, pick($state, 5000))
		}
		items = $items
		before = List.sort_with(items, |_, _| Before)
		after = List.sort_with(items, |_, _| After)
		cyclic = List.sort_with(items, |a, b| if ((a + b) % 3 == 0) Before else if ((a * 7 + b) % 5 == 0) Same else After)
		texts = List.map(items, |n| "a string too long to store inline: ${n.to_str()}")
		sorted_texts = List.sort_with(texts, |a, b| if ((Str.count_utf8_bytes(a) + Str.count_utf8_bytes(b)) % 2 == 0) After else Before)
		expected = summary(items)
		if summary(before) != expected or summary(after) != expected or summary(cyclic) != expected {
			crash "a sort changed which numbers are in the list"
		}
		if List.len(sorted_texts) != len or byte_sum(sorted_texts) != byte_sum(texts) {
			crash "a sort changed which strings are in the list"
		}
		echo!("sort ${expected} ${byte_sum(sorted_texts).to_str()}\n")
	}
	Ok({})
}
