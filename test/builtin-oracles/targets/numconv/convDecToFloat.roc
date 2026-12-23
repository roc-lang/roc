app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecConv
import Exact
import Probe
import Wide

## `Dec.to_f64`, `Dec.to_f32_wrap` and `Dec.to_f32_try` round the exact
## rational `attos / 10^18` to the nearest float, ties to even, in one step.
## Every Dec is inside the finite F32 range, so `to_f32_try` always succeeds.
## The reference divides the shifted magnitude by 10^18 on integers and
## rounds once, with the remainder as the sticky bit.
convert = |x| {
	f64: x.to_f64(),
	f32: x.to_f32_wrap(),
	f32_try: x.to_f32_try(),
}

## Round `mag / 10^18` to the format.
divide : Bool, U128, Exact.Fmt -> U64
divide = |neg, mag, fmt| {
	if mag == 0 {
		return 0
	}
	shift = 128 - Exact.bit_length(mag)
	numerator = mag.shl_wrap(shift)
	Exact.round(neg, numerator // DecConv.scale, 0 - shift.to_i64(), numerator % DecConv.scale != 0, fmt)
}

## Round the attos to the format first, then divide: two roundings.
twice : Bool, U128, Exact.Fmt -> U64
twice = |neg, mag, fmt| match Exact.classify(Exact.round(Bool.False, mag, 0, Bool.False, fmt), fmt) {
	Num(f) if f.e >= 0 => divide(neg, f.m.to_u128().shl_wrap(f.e.to_u8_wrap()), fmt)
	_ => divide(neg, mag, fmt)
}

## Divide, dropping the remainder and every bit past the precision.
truncated : Bool, U128, Exact.Fmt -> U64
truncated = |neg, mag, fmt| {
	if mag == 0 {
		return 0
	}
	shift = 128 - Exact.bit_length(mag)
	q = mag.shl_wrap(shift) // DecConv.scale
	length = Exact.bit_length(q)
	keep = fmt.frac + 1
	cut = if (length > keep) q.bitwise_and(U128.highest.shl_wrap(length - keep)) else q
	Exact.round(neg, cut, 0 - shift.to_i64(), Bool.False, fmt)
}

kill! : Str, Str, U64, U64, U64 => {}
kill! = |goal, name, got, want, mutated| {
	if mutated != want {
		if mutated == got {
			crash "${goal} went undetected for ${name}"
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
	before = Star.live_alloc_count!()
	{ value: r, stats } = Star.measure!("Dec to float", || convert(x))
	Probe.check!("Dec to float", Probe.none, stats)
	Probe.baseline!("Dec to float", before)
	want64 = divide(a.neg, a.mag, Exact.f64)
	want32 = divide(a.neg, a.mag, Exact.f32)
	got64 = r.f64.to_bits()
	got32 = r.f32.to_bits().to_u64()
	try32 = r.f32_try.map_ok(|f| f.to_bits().to_u64())
	if got64 != want64 {
		crash "Dec.to_f64(${DecConv.show(a)}) returned bits ${got64.to_str()}, expected ${want64.to_str()}"
	}
	if got32 != want32 {
		crash "Dec.to_f32_wrap(${DecConv.show(a)}) returned bits ${got32.to_str()}, expected ${want32.to_str()}"
	}
	if try32 != Ok(want32) {
		crash "Dec.to_f32_try(${DecConv.show(a)}) returned ${Str.inspect(try32)}, expected Ok(${want32.to_str()})"
	}
	Star.mark!(if (a.mag % DecConv.scale == 0) "whole" else "fraction")
	if a.mag > 9007199254740992 {
		Star.mark!("beyond 2^53 attos")
	}
	kill!("mutant:double rounding", "Dec.to_f64", got64, want64, twice(a.neg, a.mag, Exact.f64))
	kill!("mutant:double rounding", "Dec.to_f32_wrap", got32, want32, twice(a.neg, a.mag, Exact.f32))
	through = match Exact.classify(want64, Exact.f64) {
		Num(f) => Exact.round(f.neg, f.m.to_u128(), f.e, Bool.False, Exact.f32)
		_ => want32
	}
	kill!("mutant:through F64", "Dec.to_f32_wrap", got32, want32, through)
	kill!("mutant:truncate", "Dec.to_f64", got64, want64, truncated(a.neg, a.mag, Exact.f64))
	kill!("mutant:truncate", "Dec.to_f32_wrap", got32, want32, truncated(a.neg, a.mag, Exact.f32))
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

raw : U64, U64 -> DecConv.Input
raw = |hi, lo| DecConv.raw(hi, lo)

target = Fuzz.target_with!({
	name: "convDecToFloat",
	generator: DecConv.generator,
	examples: DecConv.examples.concat([
		Fuzz.example({ name: "double rounding in F64", revision: "1", make: || raw(31, 16287871430751951976) }),
		Fuzz.example({ name: "second double rounding in F64", revision: "1", make: || raw(49, 12977820137690937815) }),
		Fuzz.example({ name: "2^53 + 1 attos", revision: "1", make: || raw(0, 9007199254740993) }),
		Fuzz.example({ name: "a tenth", revision: "1", make: || raw(0, 100000000000000000) }),
		# Non-power-of-two Dec.to_f64 boundaries (#13919): 4027.0 and 612.39.
		Fuzz.example({ name: "4027 non-power-of-two", revision: "1", make: || raw(218, 5609791931317747712) }),
		Fuzz.example({ name: "612.39", revision: "1", make: || raw(33, 3647445567584796672) }),
		# One atto above the F32 midpoint 1 + 2^-24: through F64 it is the tie.
		Fuzz.example({ name: "just above an F32 midpoint", revision: "1", make: || raw(0, 1000000059604644776) }),
	]),
	test!,
	show: |input| "${Str.inspect(input)} = ${DecConv.show(DecConv.attos(input))}",
}).with_goals(["whole", "fraction", "beyond 2^53 attos", "mutant:double rounding", "mutant:through F64", "mutant:truncate", "mutant:allocating conversion"])
