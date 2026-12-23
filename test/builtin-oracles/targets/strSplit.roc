app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TextProbe

Input : { text : Str, delimiter : Str }

# Scan left to right and advance by the whole delimiter after each hit.
# A nonempty valid UTF-8 delimiter can never start at a continuation byte.
reference : List(U8), List(U8) -> List(List(U8))
reference = |bytes, separator| {
	if separator.is_empty() {
		return [bytes]
	}
	var $fields = []
	var $start = 0.U64
	var $i = 0.U64
	while $i + separator.len() <= bytes.len() {
		if TextProbe.matches(bytes, separator, $i) {
			$fields = $fields.append(bytes.sublist({ start: $start, len: $i - $start }))
			$i = $i + separator.len()
			$start = $i
		} else {
			$i = $i + 1
		}
	}
	$fields.append(bytes.drop_first($start))
}

inspect : List(List(U8)), List(Str) -> [Valid, Count, Field(U64)]
inspect = |expected, actual| {
	if expected.len() != actual.len() {
		return Count
	}
	var $i = 0.U64
	for field in actual {
		if expected.get($i) != Ok(field.to_utf8()) {
			return Field($i)
		}
		$i = $i + 1
	}
	Valid
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ text, delimiter } = input
	n = text.count_utf8_bytes()
	if n > 1024 or delimiter.count_utf8_bytes() > 1024 {
		return Fuzz.reject
	}
	TextProbe.boundary!(n)
	before = TextProbe.bytes(text)
	separator = TextProbe.bytes(delimiter)
	expected = reference(before, separator)
	# Only the result list may allocate. All fields are inline or slices.
	limit = { calls: 1, bytes: 24 * expected.len() + 16 }
	{ value, stats } = Star.measure!("split", || text.split_on(delimiter))
	TextProbe.control!(limit, n, stats)
	if inspect(expected, value) != Valid {
		crash "split expected ${Str.inspect(expected)}, got ${Str.inspect(value)}"
	}
	if Str.join_with(value, delimiter) != text {
		crash "split fields did not rejoin"
	}
	TextProbe.check(before, text)
	TextProbe.check(separator, delimiter)

	{ owner, slice } = TextProbe.window(text)
	snapshot = TextProbe.bytes(owner)
	view = Star.measure!("slice", || slice.split_on(delimiter))
	TextProbe.check_budget(limit, view.stats)
	if inspect(expected, view.value) != Valid {
		crash "split of a slice returned incorrect offsets"
	}
	TextProbe.check(snapshot, owner)

	# The fields must also stay live after the last input reference drops.
	spare = Str.with_capacity(n + 64).concat(text)
	unique = Star.measure!("unique", || spare.split_on(delimiter))
	TextProbe.check_budget(limit, unique.stats)
	if inspect(expected, unique.value) != Valid {
		crash "fields did not survive their input"
	}

	if !separator.is_empty() {
		{ owner: delim_owner, slice: delim_slice } = TextProbe.window(delimiter)
		delim_snap = TextProbe.bytes(delim_owner)
		sliced_delim = Star.measure!("split sliced delimiter", || text.split_on(delim_slice))
		if inspect(expected, sliced_delim.value) != Valid or delim_owner.to_utf8() != delim_snap {
			crash "split_on failed or mutated sliced delimiter"
		}
		if separator.len() > 16 {
			Star.mark!("two-way delimiter")
		}
	}

	for kind in TextProbe.shapes {
		{ value: tv, holder: th, holder_bytes: thb } = TextProbe.shape(text, kind)
		{ value: dv, holder: dh, holder_bytes: dhb } = TextProbe.shape(delimiter, kind)
		shaped = Star.measure!("shape", || tv.split_on(dv))
		TextProbe.check_budget(limit, shaped.stats)
		if inspect(expected, shaped.value) != Valid {
			crash "split_on disagreed on ${Str.inspect(kind)}"
		}
		TextProbe.check(thb, th)
		TextProbe.check(dhb, dh)
		for field in shaped.value {
			field_bytes = TextProbe.bytes(field)
			if TextProbe.bytes(field.concat("").with_ascii_uppercased()) != TextProbe.bytes(field.with_ascii_uppercased()) {
				crash "split_on field concat(\"\") disagreed on ${Str.inspect(kind)}"
			}
			if TextProbe.bytes(field) != field_bytes {
				crash "split_on field mutated after concat(\"\")"
			}
		}
		TextProbe.check(thb, th)
	}
	static_src = "static-literal--abc--static-literal--def--end"
	static_delim = "static-literal--"
	static_split = Star.measure!("static split", || static_src.split_on(static_delim))
	TextProbe.check_budget({ calls: 1, bytes: 128 }, static_split.stats)
	if static_split.value != ["", "abc--", "def--end"] {
		crash "split_on disagreed on static literal"
	}

	if separator.is_empty() {
		if inspect(expected, []) != Count {
			crash "empty separator discarded input"
		}
		Star.mark!("mutant:empty separator")
	}
	if expected.len() >= 2 {
		# This mutant passes a rejoin-only oracle for every input.
		if inspect(expected, [text]) != Count {
			crash "no-op split went undetected"
		}
		Star.mark!("mutant:unsplit")
		if expected.get(0) == Ok([]) {
			if inspect(expected, value.drop_first(1)) != Count {
				crash "lost leading empty field"
			}
			Star.mark!("mutant:leading empty")
		}
		if expected.last() == Ok([]) {
			if inspect(expected, value.drop_last(1)) != Count {
				crash "lost trailing empty field"
			}
			Star.mark!("mutant:trailing empty")
		}
		if expected.get(0) != expected.get(1) {
			if inspect(expected, value.swap(0, 1) ?? crash "missing field") != Field(0) {
				crash "wrong first field went undetected"
			}
			Star.mark!("mutant:field order")
		}
		if delimiter.count_utf8_bytes() > 1 {
			Star.mark!("multibyte separator")
		}
	}
	if before == [97, 97, 97] and separator == [97, 97] {
		if inspect(expected, ["", "", ""]) != Count {
			crash "overlapping delimiters went undetected"
		}
		Star.mark!("mutant:overlap")
	}
	if n >= 50 and expected.len() == 3 and expected.get(1) == Ok([]) {
		Star.mark!("interior slice")
		if inspect(expected, value.drop_at(1)) != Count {
			crash "collapsed repeated separators went undetected"
		}
		Star.mark!("mutant:coalesced")
	}
	Fuzz.keep
}

dense : U64 -> Input
dense = |n| { text: ",".repeat(n), delimiter: "," }

property = Fuzz.target_with!({
	name: "strSplit",
	generator: Fuzz.map2(TextProbe.text, TextProbe.text, |text, delimiter| { text, delimiter }),
	examples: [
		Fuzz.example({ name: "both empty", revision: "1", make: || { text: "", delimiter: "" } }),
		Fuzz.example({ name: "empty separator", revision: "1", make: || { text: "abc", delimiter: "" } }),
		Fuzz.example({ name: "empty text", revision: "1", make: || { text: "", delimiter: "," } }),
		Fuzz.example({ name: "long separator", revision: "1", make: || { text: "ab", delimiter: "abc" } }),
		Fuzz.example({ name: "exact match", revision: "1", make: || { text: "🦆", delimiter: "🦆" } }),
		Fuzz.example({ name: "overlapping", revision: "1", make: || { text: "aaa", delimiter: "aa" } }),
		Fuzz.example({ name: "partial suffix", revision: "1", make: || { text: "ababababa", delimiter: "aba" } }),
		Fuzz.example({ name: "leading interior trailing", revision: "1", make: || { text: ",a,,b,", delimiter: "," } }),
		Fuzz.example({ name: "multibyte", revision: "1", make: || { text: "λ🦆中🦆λ", delimiter: "🦆" } }),
		Fuzz.example({ name: "embedded NUL", revision: "1", make: || { text: "x".concat(TextProbe.nul).concat("y"), delimiter: TextProbe.nul } }),
		Fuzz.example({ name: "inline", revision: "1", make: || dense(23) }),
		Fuzz.example({ name: "heap", revision: "1", make: || dense(24) }),
		Fuzz.example({ name: "shared fields", revision: "1", make: || { text: TextProbe.sample(48).concat("::::").concat("世".repeat(16)), delimiter: "::" } }),
		Fuzz.example({ name: "missing", revision: "1", make: || { text: TextProbe.sample(1024), delimiter: "xy" } }),
		Fuzz.example({ name: "two-way 17B periodic", revision: "1", make: || { text: "abababababababababababababababababab", delimiter: "ababababababababa" } }),
		Fuzz.example({ name: "two-way 24B non-periodic", revision: "1", make: || { text: "prefix-0123456789abcdefghijklmn-mid-0123456789abcdefghijklmn-end", delimiter: "0123456789abcdefghijklmn" } }),
		Fuzz.example({ name: "two-way 32B backward periodic", revision: "1", make: || { text: "Xabababababababababababababababa-tail-Xabababababababababababababababa", delimiter: "Xabababababababababababababababa" } }),
	],
	test!,
	show: Str.inspect,
}).with_goals(TextProbe.goals.concat(["multibyte separator", "two-way delimiter", "mutant:extra request", "mutant:empty separator", "mutant:unsplit", "mutant:leading empty", "mutant:trailing empty", "mutant:field order", "mutant:overlap", "mutant:coalesced"]))

target = Star.suite([
	property,
	Bench.workload({ name: "dense", cases: TextProbe.sizes, setup: dense, run: |input| input.text.split_on(input.delimiter), max_growth: Linear }),
	Bench.workload({ name: "missing", cases: TextProbe.sizes, setup: TextProbe.sample, run: |text| text.split_on("xy"), max_growth: Linear }),
	Bench.workload({ name: "two-way periodic missing", cases: TextProbe.sizes, setup: |n| { text: "a".repeat(n), delimiter: "a".repeat(n // 2).concat("b") }, run: |input| input.text.split_on(input.delimiter), max_growth: Linear }),
])
