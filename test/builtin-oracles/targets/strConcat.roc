app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TextProbe

Input : { left : Str, right : Str }

# The first geometric step can reserve 64 bytes. Subsequent steps at
# most double the left capacity. A shared copy keeps the used length.
budget : U64 -> TextProbe.Budget
budget = |n| {
	if n <= 23 {
		TextProbe.none
	} else {
		{ calls: 1, bytes: if (n < 32) 72 else 2 * n + 8 }
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ left, right } = input
	if left.count_utf8_bytes() > 1024 or right.count_utf8_bytes() > 1024 {
		return Fuzz.reject
	}
	first = TextProbe.bytes(left)
	second = TextProbe.bytes(right)
	expected = first.concat(second)
	n = expected.len()
	TextProbe.boundary!(n)
	{ value, stats } = Star.measure!("shared", || left.concat(right))
	TextProbe.control!(budget(n), n, stats)
	TextProbe.check(expected, value)
	if value.count_utf8_bytes() != first.len() + second.len() {
		crash "concatenated string has the wrong byte length"
	}

	# A fresh left with room for the whole result must not grow.
	spare = Str.with_capacity(n + 64).concat(left)
	reserved = Star.measure!("reserved concat", || spare.concat(right))
	TextProbe.check_budget(TextProbe.none, reserved.stats)
	TextProbe.check(expected, reserved.value)
	if first.len() >= 24 and second.len() >= 24 {
		Star.mark!("spare capacity")
	}

	# Test overlapping operands and verify the original independently.
	self = Star.measure!("self", || left.concat(left))
	TextProbe.check_budget(budget(first.len() * 2), self.stats)
	TextProbe.check(first.concat(first), self.value)
	{ owner, slice } = TextProbe.window(right)
	snapshot = TextProbe.bytes(owner)
	view = Star.measure!("overlap", || owner.concat(slice))
	TextProbe.check_budget(budget(snapshot.len() + second.len()), view.stats)
	TextProbe.check(snapshot.concat(second), view.value)
	TextProbe.check(snapshot, owner)
	TextProbe.check(second, slice)
	TextProbe.check(first, left)
	TextProbe.check(second, right)
	# Exercise the 5-shape matrix (exact Fresh, Spare, unique Slice, Shared, SharedSlice) and static literals.
	for kind in TextProbe.shapes {
		{ value: lv, holder: lh, holder_bytes: lhb } = TextProbe.shape(left, kind)
		{ value: rv, holder: rh, holder_bytes: rhb } = TextProbe.shape(right, kind)
		shaped = Star.measure!("shape", || lv.concat(rv))
		TextProbe.check_budget(budget(n), shaped.stats)
		TextProbe.check(expected, shaped.value)
		TextProbe.check(lhb, lh)
		TextProbe.check(rhb, rh)
	}
	static_str = "static-literal-string-longer-than-23-bytes"
	static_bytes = TextProbe.bytes(static_str)
	static_left = Star.measure!("static left", || static_str.concat(right))
	TextProbe.check_budget(budget(static_bytes.len() + second.len()), static_left.stats)
	TextProbe.check(static_bytes.concat(second), static_left.value)
	static_right = Star.measure!("static right", || left.concat(static_str))
	TextProbe.check_budget(budget(first.len() + static_bytes.len()), static_right.stats)
	TextProbe.check(first.concat(static_bytes), static_right.value)

	if second.len() >= 24 {
		Star.mark!("interior slice")
		if TextProbe.content(snapshot, snapshot.update(0, |b| b.plus_wrap(1)) ?? snapshot) != Bytes {
			crash "write through retained alias went undetected"
		}
		Star.mark!("mutant:alias")
	}
	if !first.is_empty() and !second.is_empty() {
		if TextProbe.content(expected, first) != Length {
			crash "dropped right operand went undetected"
		}
		Star.mark!("mutant:dropped operand")
		if first.len() == second.len() and first != second {
			if TextProbe.content(expected, second.concat(first)) != Bytes {
				crash "reversed operands went undetected"
			}
			Star.mark!("mutant:swapped operands")
			if TextProbe.content(expected, first.concat(first)) != Bytes {
				crash "duplicated left operand went undetected"
			}
			Star.mark!("mutant:duplicated left")
		}
	}
	Fuzz.keep
}

property = Fuzz.target_with!({
	name: "strConcat",
	generator: Fuzz.map2(TextProbe.text, TextProbe.text, |left, right| { left, right }),
	examples: [
		Fuzz.example({ name: "empty", revision: "1", make: || { left: "", right: "" } }),
		Fuzz.example({ name: "empty left", revision: "1", make: || { left: "", right: TextProbe.sample(40) } }),
		Fuzz.example({ name: "empty right", revision: "1", make: || { left: TextProbe.sample(40), right: "" } }),
		Fuzz.example({ name: "equal widths", revision: "1", make: || { left: "世", right: "界" } }),
		Fuzz.example({ name: "embedded NUL", revision: "1", make: || { left: "a".concat(TextProbe.nul), right: "é" } }),
		Fuzz.example({ name: "inline", revision: "1", make: || { left: TextProbe.sample(19), right: "🦆" } }),
		Fuzz.example({ name: "first heap byte", revision: "1", make: || { left: TextProbe.sample(23), right: "Z" } }),
		Fuzz.example({ name: "two heap strings", revision: "1", make: || { left: TextProbe.sample(48), right: "🦆".repeat(12) } }),
		Fuzz.example({ name: "wide right", revision: "1", make: || { left: "A", right: "世".repeat(300) } }),
	],
	test!,
	show: Str.inspect,
}).with_goals(TextProbe.goals.concat(["spare capacity", "mutant:extra request", "mutant:alias", "mutant:dropped operand", "mutant:swapped operands", "mutant:duplicated left"]))

target = Star.suite([
	property,
	Bench.workload({ name: "equal sizes", cases: TextProbe.sizes, setup: |n| { left: TextProbe.sample(n), right: "y".repeat(n) }, run: |input| input.left.concat(input.right), max_growth: Linear }),
	Bench.in_place({
		name: "growth loop",
		cases: TextProbe.sizes,
		setup: |n| ("", n),
		update: |(s, n)| {
			var $out = s
			for _ in (0.U64).until(n) {
				$out = $out.concat("x")
			}
			($out, n)
		},
		max_growth: Linear,
	}),
])
