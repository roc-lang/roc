app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TextProbe

Input : { text : Str, count : U64 }

generate : Fuzz.Generator(Input)
generate = |input| {
	{ value: text, state: after_text } = TextProbe.text(input)
	{ state: after_share, .. } = after_text.ratio(1, 2)
	{ value: count, state } = after_share.u64_in_inclusive_range(0, 512)
	{ value: { text, count }, state }
}

# The result has the requested length and is periodic in the source bytes.
inspect : List(U8), U64, List(U8) -> [Valid, Length, Period]
inspect = |pattern, count, actual| {
	if actual.len() != pattern.len() * count {
		return Length
	}
	var $i = 0.U64
	for byte in actual {
		if pattern.get($i % pattern.len()) != Ok(byte) {
			return Period
		}
		$i = $i + 1
	}
	Valid
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ text, count } = input
	if text.count_utf8_bytes() > 1024 or count > 512 {
		return Fuzz.reject
	}
	before = TextProbe.bytes(text)
	length = before.len() * count
	TextProbe.boundary!(length)
	limit = if (length < 24) TextProbe.none else { calls: 1, bytes: length + 8 }
	{ value, stats } = Star.measure!("repeat", || text.repeat(count))
	TextProbe.control!(limit, length, stats)
	actual = value.to_utf8()
	if inspect(before, count, actual) != Valid {
		crash "repeat ${Str.inspect(input)} gave ${Str.inspect(actual)}"
	}
	TextProbe.check(before, text)
	{ owner, slice } = TextProbe.window(text)
	snapshot = TextProbe.bytes(owner)
	view = Star.measure!("slice", || slice.repeat(count))
	TextProbe.check_budget(limit, view.stats)
	if inspect(before, count, view.value.to_utf8()) != Valid {
		crash "repeat from an interior view corrupted the pattern"
	}
	TextProbe.check(snapshot, owner)
	for kind in TextProbe.shapes {
		{ value: tv, holder: th, holder_bytes: thb } = TextProbe.shape(text, kind)
		shaped = Star.measure!("shape", || tv.repeat(count))
		TextProbe.check_budget(limit, shaped.stats)
		if inspect(before, count, shaped.value.to_utf8()) != Valid {
			crash "repeat disagreed on ${Str.inspect(kind)}"
		}
		TextProbe.check(thb, th)
	}
	static_pat = "static-literal-pattern-over-24-bytes"
	static_res = Star.measure!("static repeat", || static_pat.repeat(count.min(4)))
	static_len = static_pat.count_utf8_bytes() * count.min(4)
	static_limit = if (static_len < 24) TextProbe.none else { calls: 1, bytes: static_len + 8 }
	TextProbe.check_budget(static_limit, static_res.stats)
	if inspect(TextProbe.bytes(static_pat), count.min(4), static_res.value.to_utf8()) != Valid {
		crash "repeat disagreed on static literal"
	}

	if before.len() >= 24 and count > 1 {
		Star.mark!("interior slice")
	}

	if count == 0 and !before.is_empty() {
		if value != "" or inspect(before, count, before) != Length {
			crash "zero repetitions kept the source"
		}
		Star.mark!("mutant:zero copied once")
	}
	if length > 0 {
		if inspect(before, count, actual.drop_last(before.len())) != Length {
			crash "missing final copy went undetected"
		}
		Star.mark!("mutant:short count")
	}
	if before == [97, 98, 99] and count == 7 {
		if inspect(before, count, List.repeat(97, length)) != Period {
			crash "single-byte fill used for a multibyte pattern"
		}
		Star.mark!("mutant:byte fill")
		wrong_tail = actual.drop_last(3).concat([98, 99, 97])
		if inspect(before, count, wrong_tail) != Period {
			crash "misaligned tail survived a partial doubling"
		}
		Star.mark!("mutant:tail offset")
	}
	if count == 512 and before.len() > 1 {
		Star.mark!("maximum count")
	}
	Fuzz.keep
}

property = Fuzz.target_with!({
	name: "strRepeat",
	generator: generate,
	examples: [
		Fuzz.example({ name: "empty", revision: "1", make: || { text: "", count: 512 } }),
		Fuzz.example({ name: "zero", revision: "1", make: || { text: TextProbe.sample(48), count: 0 } }),
		Fuzz.example({ name: "identity", revision: "1", make: || { text: TextProbe.sample(48), count: 1 } }),
		Fuzz.example({ name: "inline", revision: "1", make: || { text: "x", count: 23 } }),
		Fuzz.example({ name: "heap", revision: "1", make: || { text: "🦆", count: 6 } }),
		Fuzz.example({ name: "tail copy", revision: "1", make: || { text: "abc", count: 7 } }),
		Fuzz.example({ name: "embedded NUL", revision: "1", make: || { text: TextProbe.nul.concat("世界"), count: 33 } }),
		Fuzz.example({ name: "heap pattern", revision: "1", make: || { text: "🦆a".repeat(8), count: 2 } }),
		Fuzz.example({ name: "maximum", revision: "1", make: || { text: "xy", count: 512 } }),
	],
	test!,
	show: Str.inspect,
}).with_goals(TextProbe.goals.concat(["maximum count", "mutant:extra request", "mutant:zero copied once", "mutant:short count", "mutant:byte fill", "mutant:tail offset"]))

target = Star.suite([
	property,
	Bench.workload({ name: "pattern", cases: TextProbe.sizes, setup: |n| { text: "abc", count: n }, run: |input| input.text.repeat(input.count), max_growth: Linear }),
])
