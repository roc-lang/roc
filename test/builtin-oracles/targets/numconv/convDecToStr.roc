app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecConv
import Probe
import Wide

## `Dec.to_str` and `Str.inspect` of a `Dec` print the exact value: an
## optional `-`, the whole digits (`0` when there are none), a point, and the
## fractional digits without trailing zeros, keeping one `0` for a whole
## number. The reference splits the attos with U128 division. Results of up
## to 23 bytes are inline strings; longer ones allocate one buffer.
text : Wide.Value -> List(U8)
text = |a| {
	whole = Wide.text(Wide.value(Bool.False, a.mag // DecConv.scale))
	fraction = Wide.text(Wide.value(Bool.False, a.mag % DecConv.scale))
	padded = List.repeat('0', 18 - fraction.len()).concat(fraction)
	var $end = padded.len()
	while $end > 1 and padded.get($end - 1) == Ok('0') {
		$end = $end - 1
	}
	sign = if (a.neg) ['-'] else []
	sign.concat(whole).append('.').concat(padded.take_first($end))
}

budget : U64 -> Probe.Budget
budget = |n| if (n <= 23) Probe.none else { calls: 1, bytes: 64, live: 1 }

kill! : Str, List(U8), Str, List(U8) => {}
kill! = |goal, want, got, mutated| {
	if mutated != want {
		if mutated == got.to_utf8() {
			crash "${goal} went undetected"
		}
		Star.mark!(goal)
	}
}

test! : DecConv.Input => Fuzz.Outcome
test! = |input| {
	if !DecConv.valid(input) {
		return Fuzz.reject
	}
	a = DecConv.attos(input)
	x = DecConv.dec(a)
	want = text(a)
	n = want.len()
	kept = if (n <= 23) 0 else 1
	before = Star.live_alloc_count!()
	shown = Star.measure!("Dec.to_str", || x.to_str())
	Probe.check!("Dec.to_str", budget(n), shown.stats)
	Probe.settled!("Dec.to_str", before, kept)
	if shown.value.to_utf8() != want {
		crash "Dec.to_str(${DecConv.show(a)}) returned ${Str.inspect(shown.value)}"
	}
	inspect_before = Star.live_alloc_count!()
	inspected = Star.measure!("Str.inspect(Dec)", || Str.inspect(x))
	Probe.check!("Str.inspect(Dec)", budget(n), inspected.stats)
	Probe.settled!("Str.inspect(Dec)", inspect_before, kept)
	if inspected.value.to_utf8() != want {
		crash "Str.inspect(${DecConv.show(a)}) returned ${Str.inspect(inspected.value)}"
	}
	Star.mark!(if (n <= 23) "inline" else "heap")
	if n == 23 {
		Star.mark!("inline limit")
	}
	if n == 24 {
		Star.mark!("heap boundary")
	}
	fraction = a.mag % DecConv.scale
	if fraction == 0 {
		Star.mark!("whole")
		# Printing a whole number without its `.0`.
		kill!("mutant:bare whole", want, shown.value, want.drop_last(2))
	} else {
		Star.mark!("fraction")
		# Keeping the trailing zeros of the eighteen fractional digits.
		padded = want.concat(List.repeat('0', 1))
		kill!("mutant:trailing zero", want, shown.value, padded)
		# Losing the leading zeros of the fraction.
		if fraction < 100_000_000_000_000_000 {
			Star.mark!("leading fractional zero")
			point = want.find_first_index(|c| c == '.') ?? 0
			kill!("mutant:lost fractional zero", want, shown.value, want.take_first(point + 1).concat(want.drop_first(point + 2)))
		}
	}
	if a.neg {
		Star.mark!("negative")
		kill!("mutant:lost sign", want, shown.value, want.drop_first(1))
	}
	if a.mag < DecConv.scale {
		Star.mark!("below one")
	}
	kill!("mutant:missing digit", want, shown.value, want.drop_last(1))
	Fuzz.keep
}

raw : U64, U64 -> DecConv.Input
raw = |hi, lo| DecConv.raw(hi, lo)

target = Fuzz.target_with!({
	name: "convDecToStr",
	generator: DecConv.generator,
	examples: DecConv.examples.concat([
		# 12345678901234567890.12 is 23 bytes; one more fractional digit is 24.
		Fuzz.example({ name: "23 bytes", revision: "1", make: || raw(669260594276348691, 14140537992721465344) }),
		Fuzz.example({ name: "24 bytes", revision: "1", make: || raw(669260594276348691, 14143537992721465344) }),
	]),
	test!,
	show: |input| "${Str.inspect(input)} = ${DecConv.show(DecConv.attos(input))}",
}).with_goals([
	"inline",
	"heap",
	"inline limit",
	"heap boundary",
	"whole",
	"fraction",
	"leading fractional zero",
	"negative",
	"below one",
	"mutant:bare whole",
	"mutant:trailing zero",
	"mutant:lost fractional zero",
	"mutant:lost sign",
	"mutant:missing digit",
])
