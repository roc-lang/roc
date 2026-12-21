app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import IntConv
import Probe
import Wide

## `to_str` of every integer type, and `Str.inspect` of each, produce an
## optional `-` and the decimal digits with no leading zeros. The reference
## digits come from U128 division in the `Wide` model. Results of up to 23
## bytes are inline strings and allocate nothing; longer ones (only U128 and
## I128 reach them) allocate one buffer.
sources = |p| {
	u8: Wide.to_u8(Wide.from_pattern(p, Wide.u8)),
	i8: Wide.to_i8(Wide.from_pattern(p, Wide.i8)),
	u16: Wide.to_u16(Wide.from_pattern(p, Wide.u16)),
	i16: Wide.to_i16(Wide.from_pattern(p, Wide.i16)),
	u32: Wide.to_u32(Wide.from_pattern(p, Wide.u32)),
	i32: Wide.to_i32(Wide.from_pattern(p, Wide.i32)),
	u64: Wide.to_u64(Wide.from_pattern(p, Wide.u64)),
	i64: Wide.to_i64(Wide.from_pattern(p, Wide.i64)),
	u128: Wide.to_u128(Wide.from_pattern(p, Wide.u128)),
	i128: Wide.to_i128(Wide.from_pattern(p, Wide.i128)),
}

## The longest rendering of a type: only U128 and I128 pass 23 bytes.
longest : Wide.Type -> U64
longest = |t| {
	low = Wide.text(Wide.min(t)).len()
	high = Wide.text(Wide.max(t)).len()
	if (low > high) low else high
}

budget : U64 -> Probe.Budget
budget = |n| if (n <= 23) Probe.none else { calls: 1, bytes: 64, live: 1 }

judge : List(U8), Str -> [Correct, Length, Digits]
judge = |want, got| {
	bytes = got.to_utf8()
	if bytes.len() != want.len() {
		Length
	} else if bytes != want {
		Digits
	} else {
		Correct
	}
}

kill! : Str, List(U8), Str, List(U8) => {}
kill! = |goal, want, got, mutated| {
	if mutated != want {
		text = Str.from_utf8(mutated) ?? crash "mutant text is not UTF-8"
		if judge(want, text) == Correct or text == got {
			crash "${goal} went undetected"
		}
		Star.mark!(goal)
	}
}

render! : Str, Wide.Value, (() => Str), (() => Str) => {}
render! = |name, v, to_str!, inspect!| {
	want = Wide.text(v)
	n = want.len()
	kept = if (n <= 23) 0 else 1
	before = Star.live_alloc_count!()
	shown = Star.measure!("${name}.to_str", || to_str!())
	Probe.check!("${name}.to_str", budget(n), shown.stats)
	Probe.settled!("${name}.to_str", before, kept)
	if judge(want, shown.value) != Correct {
		crash "${name}.to_str(${Wide.show(v)}) returned ${Str.inspect(shown.value)}"
	}
	inspect_before = Star.live_alloc_count!()
	inspected = Star.measure!("Str.inspect(${name})", || inspect!())
	Probe.check!("Str.inspect(${name})", budget(n), inspected.stats)
	Probe.settled!("Str.inspect(${name})", inspect_before, kept)
	if judge(want, inspected.value) != Correct {
		crash "Str.inspect(${name} ${Wide.show(v)}) returned ${Str.inspect(inspected.value)}"
	}
	Star.mark!(if (n <= 23) "${name} inline" else "${name} heap")
	if n == 23 {
		Star.mark!("${name} inline limit")
	}
	if n == 24 {
		Star.mark!("${name} heap boundary")
	}
	if v.neg {
		Star.mark!("${name} negative")
		kill!("mutant:lost sign", want, shown.value, want.drop_first(1))
	}
	kill!("mutant:missing digit", want, shown.value, want.drop_last(1))
	kill!("mutant:leading zero", want, shown.value, (if (v.neg) ['-', '0'] else ['0']).concat(want.drop_first(if (v.neg) 1 else 0)))
	if n >= 2 {
		swapped = want.drop_last(2).concat(want.take_last(2).rev())
		kill!("mutant:reversed digits", want, shown.value, swapped)
	}
	if n == 24 {
		# Two buffers for one rendering must break the heap budget.
		extra = Star.measure!("extra buffer control", || (List.repeat(shown.stats.entry_live_bytes, 1), List.repeat(shown.stats.entry_live_bytes, 2)))
		if Probe.over(budget(n), extra.stats) == Valid or extra.value.0.len() + extra.value.1.len() != 3 {
			crash "an extra buffer went undetected"
		}
		Star.mark!("mutant:extra buffer")
	}
}

test! : IntConv.Input => Fuzz.Outcome
test! = |input| {
	if !IntConv.valid(input) {
		return Fuzz.reject
	}
	p = IntConv.pattern_of(input)
	s = sources(p)
	render!("U8", Wide.from_pattern(p, Wide.u8), || s.u8.to_str(), || Str.inspect(s.u8))
	render!("I8", Wide.from_pattern(p, Wide.i8), || s.i8.to_str(), || Str.inspect(s.i8))
	render!("U16", Wide.from_pattern(p, Wide.u16), || s.u16.to_str(), || Str.inspect(s.u16))
	render!("I16", Wide.from_pattern(p, Wide.i16), || s.i16.to_str(), || Str.inspect(s.i16))
	render!("U32", Wide.from_pattern(p, Wide.u32), || s.u32.to_str(), || Str.inspect(s.u32))
	render!("I32", Wide.from_pattern(p, Wide.i32), || s.i32.to_str(), || Str.inspect(s.i32))
	render!("U64", Wide.from_pattern(p, Wide.u64), || s.u64.to_str(), || Str.inspect(s.u64))
	render!("I64", Wide.from_pattern(p, Wide.i64), || s.i64.to_str(), || Str.inspect(s.i64))
	render!("U128", Wide.from_pattern(p, Wide.u128), || s.u128.to_str(), || Str.inspect(s.u128))
	render!("I128", Wide.from_pattern(p, Wide.i128), || s.i128.to_str(), || Str.inspect(s.i128))
	Fuzz.keep
}

raw : U64, U64 -> IntConv.Input
raw = |hi, lo| { mode: 0, hi, lo, k: 0, delta: 0, neg: Bool.False }

target = Fuzz.target_with!({
	name: "convIntToStr",
	generator: IntConv.generator,
	examples: IntConv.examples(Wide.i128, Wide.types.map(|t| IntConv.exact("edges", t, Wide.zero))).concat([
		Fuzz.example({ name: "23 digits", revision: "1", make: || raw(5421, 200376420520689663) }),
		Fuzz.example({ name: "24 digits", revision: "1", make: || raw(5421, 200376420520689664) }),
		Fuzz.example({ name: "23 bytes with a sign", revision: "1", make: || raw(18446744073709551073, 16582032024286527488) }),
		Fuzz.example({ name: "24 bytes with a sign", revision: "1", make: || raw(18446744073709546194, 18246367653188861953) }),
	]),
	test!,
	show: |input| Str.inspect(input),
}).with_goals(
	Wide.types.map(
		|t| {
			base = ["${t.name} inline"]
			signed = if (t.signed) ["${t.name} negative"] else []
			heap = if (longest(t) > 23) ["${t.name} heap", "${t.name} inline limit", "${t.name} heap boundary"] else []
			base.concat(signed).concat(heap)
		},
	).join().concat(["mutant:lost sign", "mutant:missing digit", "mutant:leading zero", "mutant:reversed digits", "mutant:extra buffer"]),
)
