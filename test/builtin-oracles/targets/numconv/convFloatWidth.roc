app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import Exact
import Probe

## Conversions between the float widths and to and from raw bits:
## `F32.to_f64` is exact, `F64.to_f32_wrap` rounds to nearest even with
## subnormals and overflow to infinity, `F64.to_f32_try` fails on NaN, the
## infinities and magnitudes beyond `F32.highest`, and the same-width
## conversions return their argument. `to_bits` reports every non-NaN value's
## exact bits and one canonical NaN; `from_bits` builds the value the bits
## denote. The reference rounds on integers.
##
## `mode` 0 reads raw bits (the low 32 for F32). Mode 1 takes the F64
## midpoint between an F32 value and its successor, `delta - 2` F64 steps
## away. Mode 2 starts from an anchor at an F32 range or subnormal edge.
Input : { mode : U8, raw : U64, delta : U8 }

generator : Fuzz.Generator(Input)
generator = { mode: Fuzz.u8_in(0, 2), raw: Fuzz.u64, delta: Fuzz.u8_in(0, 4) }.Fuzz

## F64 bits of the F32 range and subnormal edges, all positive.
anchors : List(U64)
anchors = [
	0x47EF_FFFF_E000_0000, # F32.highest
	0x47EF_FFFF_F000_0000, # the overflow threshold, halfway to 2^128
	0x36A0_0000_0000_0000, # the smallest F32 subnormal, 2^-149
	0x3690_0000_0000_0000, # half of it, a tie that rounds to zero
	0x3698_0000_0000_0000, # one and a half of it, a tie that rounds up
	0x3810_0000_0000_0000, # the smallest F32 normal, 2^-126
	0x380F_FFFF_C000_0000, # the largest F32 subnormal
	0x3FF0_0000_1000_0000, # 1 + 2^-24, a tie that rounds to even
]

## Move a magnitude `delta - 2` representable steps; the sign stays put.
step : U64, U8 -> U64
step = |b, delta| match delta {
	0 => if (b.bitwise_and(0x7FFF_FFFF_FFFF_FFFF) >= 2) b - 2 else b
	1 => if (b.bitwise_and(0x7FFF_FFFF_FFFF_FFFF) >= 1) b - 1 else b
	2 => b
	3 => if (b.bitwise_and(0x7FFF_FFFF_FFFF_FFFF) <= 0x7FFF_FFFF_FFFF_FFFE) b + 1 else b
	_ => if (b.bitwise_and(0x7FFF_FFFF_FFFF_FFFF) <= 0x7FFF_FFFF_FFFF_FFFD) b + 2 else b
}

f64_bits : Input -> U64
f64_bits = |input| {
	sign = input.raw.bitwise_and(0x8000_0000_0000_0000)
	match input.mode {
		0 => input.raw
		1 => {
			b = input.raw.bitwise_and(0x7F7F_FFFF)
			mid = match Exact.classify(b, Exact.f32) {
				Num(f) => Exact.round(Bool.False, f.m.to_u128() * 2 + 1, f.e - 1, Bool.False, Exact.f64)
				_ => 0
			}
			sign.bitwise_or(step(mid, input.delta))
		}
		_ => {
			start = anchors.get(input.raw % anchors.len()) ?? 0
			sign.bitwise_or(step(start, input.delta))
		}
	}
}

f32_bits : Input -> U64
f32_bits = |input| input.raw.bitwise_and(0xFFFF_FFFF)

convert = |a, b| {
	f32_to_f64: a.to_f64(),
	f32_to_f32: a.to_f32(),
	f32_to_f32_wrap: a.to_f32_wrap(),
	f32_to_f32_try: a.to_f32_try(),
	f64_to_f32_wrap: b.to_f32_wrap(),
	f64_to_f32_try: b.to_f32_try(),
	f64_to_f64: b.to_f64(),
	f64_to_f64_wrap: b.to_f64_wrap(),
	f64_to_f64_try: b.to_f64_try(),
	f32_bits: a.to_bits(),
	f64_bits: b.to_bits(),
}

## A float result reduced to bits, with every NaN collapsed to the
## canonical NaN so that payloads never matter.
Bits : [Value(U64), Failed]

f32_obs : F32 -> Bits
f32_obs = |x| if (x.is_nan()) Value(Exact.nan(Exact.f32)) else Value(x.to_bits().to_u64())

f64_obs : F64 -> Bits
f64_obs = |x| if (x.is_nan()) Value(Exact.nan(Exact.f64)) else Value(x.to_bits())

## The value of `b` in `fmt`, rounded to `out`.
narrow : U64, Exact.Fmt, Exact.Fmt -> Bits
narrow = |b, fmt, out| match Exact.classify(b, fmt) {
	Nan => Value(Exact.nan(out))
	Inf(neg) => Value(Exact.infinity(neg, out))
	Num(f) => Value(Exact.round(f.neg, f.m.to_u128(), f.e, Bool.False, out))
}

f32_max : U64
f32_max = 0x47EF_FFFF_E000_0000

fits_f32 : U64 -> Bool
fits_f32 = |b| match Exact.classify(b, Exact.f64) {
	Num(_) => b.bitwise_and(0x7FFF_FFFF_FFFF_FFFF) <= f32_max
	_ => Bool.False
}

canonical : U64, Exact.Fmt -> U64
canonical = |b, fmt| if (Exact.classify(b, fmt) == Nan) Exact.nan(fmt) else b

Check : { name : Str, got : Bits, want : Bits }

check! : Check => {}
check! = |c| {
	if c.got != c.want {
		crash "${c.name}: expected ${Str.inspect(c.want)}, got ${Str.inspect(c.got)}"
	}
}

kill! : Str, Check, Bits => {}
kill! = |goal, c, mutated| {
	if mutated != c.want {
		if mutated == c.got {
			crash "${goal} went undetected for ${c.name}"
		}
		Star.mark!(goal)
	}
}

## Exact order of two finite values, from their bits alone.
order : U64, U64, Exact.Fmt -> [Less, Equal, Greater]
order = |a, b, fmt| match (Exact.classify(a, fmt), Exact.classify(b, fmt)) {
	(Num(x), Num(y)) => {
		sx = if (x.m == 0) 0 else if (x.neg) -1 else 1
		sy = if (y.m == 0) 0 else if (y.neg) -1 else 1
		if sx != sy {
			if (sx < sy) Less else Greater
		} else if sx == 0 {
			Equal
		} else {
			# Same sign: compare magnitudes, then flip for negatives.
			c = if (x.e <= y.e) Exact.compare(x.m.to_u128(), 0, y.m.to_u128(), y.e - x.e) else reverse(Exact.compare(y.m.to_u128(), 0, x.m.to_u128(), x.e - y.e))
			if (sx < 0) reverse(c) else c
		}
	}
	_ => Equal
}

reverse : [Less, Equal, Greater] -> [Less, Equal, Greater]
reverse = |c| match c {
	Less => Greater
	Equal => Equal
	Greater => Less
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.mode > 2 or input.delta > 4 {
		return Fuzz.reject
	}
	b64 = f64_bits(input)
	b32 = f32_bits(input)
	a = F32.from_bits(b32.to_u32_wrap())
	b = F64.from_bits(b64)
	before = Star.live_alloc_count!()
	{ value: r, stats } = Star.measure!("float width conversions", || convert(a, b))
	Probe.check!("float width conversions", Probe.none, stats)
	Probe.baseline!("float width conversions", before)

	# Raw bits first: every other check reads results through to_bits.
	check!({ name: "F32.to_bits", got: Value(r.f32_bits.to_u64()), want: Value(canonical(b32, Exact.f32)) })
	check!({ name: "F64.to_bits", got: Value(r.f64_bits), want: Value(canonical(b64, Exact.f64)) })
	if a.is_nan() != (Exact.classify(b32, Exact.f32) == Nan) or b.is_nan() != (Exact.classify(b64, Exact.f64) == Nan) {
		crash "from_bits disagreed with the NaN class of its bits"
	}
	# from_bits must order values as their exact magnitudes do.
	neighbour = step(b64, 3)
	match (Exact.classify(b64, Exact.f64), Exact.classify(neighbour, Exact.f64)) {
		(Num(_), Num(_)) => {
			c = F64.from_bits(neighbour)
			seen = if (b < c) Less else if (b > c) Greater else Equal
			if order(b64, neighbour, Exact.f64) != seen {
				crash "F64.from_bits misordered ${b64.to_str()} and ${neighbour.to_str()}"
			}
		}
		_ => {}
	}
	if Exact.classify(b32, Exact.f32) == Nan and b32 != Exact.nan(Exact.f32) {
		Star.mark!("NaN payload")
		kill!("mutant:NaN payload kept", { name: "F32.to_bits", got: Value(r.f32_bits.to_u64()), want: Value(Exact.nan(Exact.f32)) }, Value(b32))
	}

	widened = { name: "F32.to_f64", got: f64_obs(r.f32_to_f64), want: narrow(b32, Exact.f32, Exact.f64) }
	check!(widened)
	same32 = Value(canonical(b32, Exact.f32))
	same64 = Value(canonical(b64, Exact.f64))
	check!({ name: "F32.to_f32", got: f32_obs(r.f32_to_f32), want: same32 })
	check!({ name: "F32.to_f32_wrap", got: f32_obs(r.f32_to_f32_wrap), want: same32 })
	check!({ name: "F32.to_f32_try", got: r.f32_to_f32_try.map_ok(f32_obs) ?? Failed, want: same32 })
	check!({ name: "F64.to_f64", got: f64_obs(r.f64_to_f64), want: same64 })
	check!({ name: "F64.to_f64_wrap", got: f64_obs(r.f64_to_f64_wrap), want: same64 })
	check!({ name: "F64.to_f64_try", got: r.f64_to_f64_try.map_ok(f64_obs) ?? Failed, want: same64 })

	narrowed = { name: "F64.to_f32_wrap", got: f32_obs(r.f64_to_f32_wrap), want: narrow(b64, Exact.f64, Exact.f32) }
	check!(narrowed)
	tried = { name: "F64.to_f32_try", got: r.f64_to_f32_try.map_ok(f32_obs) ?? Failed, want: if (fits_f32(b64)) narrow(b64, Exact.f64, Exact.f32) else Failed }
	check!(tried)

	if b32.bitwise_and(0x7FFF_FFFF) == 0 and b32 != 0 {
		Star.mark!("negative zero")
		kill!("mutant:sign of zero lost", widened, Value(0))
	}
	match Exact.classify(b64, Exact.f64) {
		Nan => Star.mark!("narrow NaN")
		Inf(_) => Star.mark!("narrow infinity")
		Num(f) => {
			want = narrow(b64, Exact.f64, Exact.f32)
			# Truncating the significand instead of rounding to nearest.
			length = Exact.bit_length(f.m.to_u128())
			cut = if (length > 24) f.m.to_u128().bitwise_and(U128.highest.shl_wrap(length - 24)) else f.m.to_u128()
			kill!("mutant:narrow truncates", narrowed, Value(Exact.round(f.neg, cut, f.e, Bool.False, Exact.f32)))
			magnitude = match want {
				Value(w) => w.bitwise_and(0x7FFF_FFFF)
				Failed => 0
			}
			if magnitude != 0 and magnitude < 0x0080_0000 {
				Star.mark!("narrow to subnormal")
				kill!("mutant:subnormal flushed", narrowed, Value(if (f.neg) 0x8000_0000 else 0))
			}
			if magnitude == 0x7F80_0000 {
				Star.mark!("narrow overflow")
				kill!("mutant:try accepts overflow", tried, want)
			}
			if b64.bitwise_and(0x7FFF_FFFF_FFFF_FFFF) == f32_max {
				Star.mark!("narrow at the F32 limit")
				kill!("mutant:try rejects the limit", tried, Failed)
			}
			if !fits_f32(b64) and magnitude == 0x7F7F_FFFF {
				Star.mark!("beyond the limit, rounding back")
				kill!("mutant:try accepts overflow", tried, want)
			}
		}
	}
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

raw : U64 -> Input
raw = |b| { mode: 0, raw: b, delta: 2 }

anchor : U64, U8 -> Input
anchor = |index, delta| { mode: 2, raw: index, delta }

target = Fuzz.target_with!({
	name: "convFloatWidth",
	generator,
	examples: [
		Fuzz.example({ name: "zero", revision: "1", make: || raw(0) }),
		Fuzz.example({ name: "negative zero", revision: "1", make: || raw(0x8000_0000_8000_0000) }),
		Fuzz.example({ name: "NaN payloads", revision: "1", make: || raw(0xFFF1_2345_FFC1_2345) }),
		Fuzz.example({ name: "infinity", revision: "1", make: || raw(0x7FF0_0000_7F80_0000) }),
		Fuzz.example({ name: "F64 infinity", revision: "1", make: || raw(0x7FF0_0000_0000_0000) }),
		Fuzz.example({ name: "F32 limit", revision: "1", make: || anchor(0, 2) }),
		Fuzz.example({ name: "just beyond the F32 limit", revision: "1", make: || anchor(0, 3) }),
		Fuzz.example({ name: "overflow threshold", revision: "1", make: || anchor(1, 2) }),
		Fuzz.example({ name: "just below the overflow threshold", revision: "1", make: || anchor(1, 1) }),
		Fuzz.example({ name: "half the smallest subnormal", revision: "1", make: || anchor(3, 2) }),
		Fuzz.example({ name: "above half the smallest subnormal", revision: "1", make: || anchor(3, 3) }),
		Fuzz.example({ name: "one and a half subnormals", revision: "1", make: || anchor(4, 2) }),
		Fuzz.example({ name: "largest subnormal", revision: "1", make: || anchor(6, 2) }),
		Fuzz.example({ name: "tie to even", revision: "1", make: || anchor(7, 2) }),
		Fuzz.example({ name: "above a tie", revision: "1", make: || anchor(7, 3) }),
		Fuzz.example({ name: "midpoint", revision: "1", make: || { mode: 1, raw: 0x3FC0_0001, delta: 2 } }),
	],
	test!,
	show: |input| "${Str.inspect(input)} = F32 bits ${f32_bits(input).to_str()}, F64 bits ${f64_bits(input).to_str()}",
}).with_goals([
	"negative zero",
	"NaN payload",
	"narrow NaN",
	"narrow infinity",
	"narrow to subnormal",
	"narrow overflow",
	"narrow at the F32 limit",
	"beyond the limit, rounding back",
	"mutant:NaN payload kept",
	"mutant:sign of zero lost",
	"mutant:narrow truncates",
	"mutant:subnormal flushed",
	"mutant:try accepts overflow",
	"mutant:try rejects the limit",
	"mutant:allocating conversion",
])
