app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import TextProbe

inspect : List(U8), Bool -> [Valid, LostBytes, PhantomBytes]
inspect = |expected, actual| {
	if expected.is_empty() {
		if (actual) Valid else PhantomBytes
	} else {
		if (actual) LostBytes else Valid
	}
}

test! : Str => Fuzz.Outcome
test! = |text| {
	n = text.count_utf8_bytes()
	if n > 1024 {
		return Fuzz.reject
	}
	TextProbe.boundary!(n)
	expected = TextProbe.bytes(text)
	{ value, stats } = Star.measure!("is_empty", || text.is_empty())
	TextProbe.control!(TextProbe.none, n, stats)
	if inspect(expected, value) != Valid or value != (n == 0) {
		crash "is_empty returned ${Str.inspect(value)} for ${Str.inspect(expected)}"
	}

	spare = Str.with_capacity(n + 64).concat(text)
	reserved = Star.measure!("spare capacity", || spare.is_empty())
	TextProbe.check_budget(TextProbe.none, reserved.stats)
	if inspect(expected, reserved.value) != Valid {
		crash "is_empty changed after reserving capacity"
	}
	if n == 0 {
		if inspect(expected, False) != PhantomBytes {
			crash "capacity mistaken for length"
		}
		Star.mark!("mutant:capacity")
	} else if expected.get(0) == Ok(0) {
		if inspect(expected, True) != LostBytes {
			crash "NUL mistaken for end of input"
		}
		Star.mark!("mutant:NUL terminator")
	} else if expected == [32] {
		if inspect(expected, True) != LostBytes {
			crash "blank text mistaken for empty"
		}
		Star.mark!("mutant:blank")
	}

	{ owner, slice } = TextProbe.window(text)
	snapshot = TextProbe.bytes(owner)
	view = Star.measure!("slice", || slice.is_empty())
	TextProbe.check_budget(TextProbe.none, view.stats)
	if inspect(expected, view.value) != Valid {
		crash "is_empty changed on an interior view"
	}
	TextProbe.check(snapshot, owner)
	TextProbe.check(expected, text)
	if n >= 24 {
		Star.mark!("interior slice")
	}
	Fuzz.keep
}

property = Fuzz.target_with!({
	name: "strIsEmpty",
	generator: TextProbe.text,
	examples: [
		Fuzz.example({ name: "empty with spare capacity", revision: "1", make: || "" }),
		Fuzz.example({ name: "space", revision: "1", make: || " " }),
		Fuzz.example({ name: "NUL", revision: "1", make: || TextProbe.nul }),
		Fuzz.example({ name: "NUL followed by text", revision: "1", make: || TextProbe.nul.concat("世") }),
		Fuzz.example({ name: "inline", revision: "1", make: || TextProbe.sample(23) }),
		Fuzz.example({ name: "heap", revision: "1", make: || "🦆".repeat(6) }),
		Fuzz.example({ name: "low length byte zero", revision: "1", make: || TextProbe.sample(256) }),
	],
	test!,
	show: Str.inspect,
}).with_goals(TextProbe.goals.concat(["mutant:capacity", "mutant:NUL terminator", "mutant:blank"]))

target = Star.suite([
	property,
	Bench.workload({ name: "length", cases: TextProbe.sizes, setup: TextProbe.sample, run: Str.is_empty, max_growth: Constant }),
])
