app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import DecConv
import IntConv
import Probe
import Wide

## Every integer type to `Dec`: the attos are exactly the value times 10^18.
## `to_dec` never fails; `U128.to_dec_try` and `I128.to_dec_try` fail
## exactly when the product leaves the I128 range.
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

convert = |s| {
	u8: s.u8.to_dec(),
	i8: s.i8.to_dec(),
	u16: s.u16.to_dec(),
	i16: s.i16.to_dec(),
	u32: s.u32.to_dec(),
	i32: s.i32.to_dec(),
	u64: s.u64.to_dec(),
	i64: s.i64.to_dec(),
	u128: s.u128.to_dec_try(),
	i128: s.i128.to_dec_try(),
}

attos : Dec -> Wide.Value
attos = |d| Wide.of_i128(d.to_attos())

Obs : { name : Str, src : Wide.Type, fallible : Bool, got : Try(Wide.Value, [OutOfRange]) }

observe : _ -> List(Obs)
observe = |r| [
	{ name: "U8.to_dec", src: Wide.u8, fallible: Bool.False, got: Ok(attos(r.u8)) },
	{ name: "I8.to_dec", src: Wide.i8, fallible: Bool.False, got: Ok(attos(r.i8)) },
	{ name: "U16.to_dec", src: Wide.u16, fallible: Bool.False, got: Ok(attos(r.u16)) },
	{ name: "I16.to_dec", src: Wide.i16, fallible: Bool.False, got: Ok(attos(r.i16)) },
	{ name: "U32.to_dec", src: Wide.u32, fallible: Bool.False, got: Ok(attos(r.u32)) },
	{ name: "I32.to_dec", src: Wide.i32, fallible: Bool.False, got: Ok(attos(r.i32)) },
	{ name: "U64.to_dec", src: Wide.u64, fallible: Bool.False, got: Ok(attos(r.u64)) },
	{ name: "I64.to_dec", src: Wide.i64, fallible: Bool.False, got: Ok(attos(r.i64)) },
	{ name: "U128.to_dec_try", src: Wide.u128, fallible: Bool.True, got: r.u128.map_ok(attos) },
	{ name: "I128.to_dec_try", src: Wide.i128, fallible: Bool.True, got: r.i128.map_ok(attos) },
]

shape : List(Obs)
shape = observe(convert(sources(0)))

expected : Wide.Value -> Try(Wide.Value, [OutOfRange])
expected = |v| match v.mag.times_try(DecConv.scale) {
	Ok(mag) if Wide.fits(Wide.value(v.neg, mag), Wide.i128) => Ok(Wide.value(v.neg, mag))
	_ => Err(OutOfRange)
}

show_try : Try(Wide.Value, [OutOfRange]) -> Str
show_try = |t| match t {
	Ok(a) => "Ok(${DecConv.show(a)})"
	Err(_) => "Err(OutOfRange)"
}

kill! : Str, Obs, Try(Wide.Value, [OutOfRange]), Try(Wide.Value, [OutOfRange]) => {}
kill! = |goal, o, want, mutated| {
	if mutated != want {
		if mutated == o.got {
			crash "${goal} went undetected for ${o.name}"
		}
		Star.mark!(goal)
	}
}

test! : IntConv.Input => Fuzz.Outcome
test! = |input| {
	if !IntConv.valid(input) {
		return Fuzz.reject
	}
	p = IntConv.pattern_of(input)
	s = sources(p)
	before = Star.live_alloc_count!()
	{ value, stats } = Star.measure!("integer to Dec", || convert(s))
	Probe.check!("integer to Dec", Probe.none, stats)
	Probe.baseline!("integer to Dec", before)
	for o in observe(value) {
		v = Wide.from_pattern(p, o.src)
		want = expected(v)
		if o.got != want {
			crash "${o.name}(${Wide.show(v)}): expected ${show_try(want)}, got ${show_try(o.got)}"
		}
		match want {
			Ok(a) => {
				Star.mark!(if (o.fallible) "${o.name} ok" else o.name)
				# Forgetting the scale, or scaling by one power of ten too few.
				kill!("mutant:unscaled", o, want, Ok(v))
				kill!("mutant:scale off by ten", o, want, Ok(Wide.value(a.neg, a.mag // 10)))
				if o.fallible and v.mag == Wide.max(Wide.i128).mag // DecConv.scale {
					Star.mark!("${o.name} largest")
					kill!("mutant:edge rejected", o, want, Err(OutOfRange))
				}
			}
			Err(_) => {
				Star.mark!("${o.name} out of range")
				# Wrapping the product instead of failing.
				kill!("mutant:product wraps", o, want, Ok(Wide.from_pattern(v.mag.times_wrap(DecConv.scale), Wide.i128)))
			}
		}
	}
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

## The largest whole Dec, 170141183460469231731, and one more.
largest : Bool, U64 -> IntConv.Input
largest = |neg, extra| {
	# 170141183460469231731 is 9 * 2^64 + 4120486797083267187.
	if neg {
		{ mode: 0, hi: 0xFFFF_FFFF_FFFF_FFF6, lo: 14326257276626284429 - extra, k: 0, delta: 0, neg: Bool.False }
	} else {
		{ mode: 0, hi: 9, lo: 4120486797083267187 + extra, k: 0, delta: 0, neg: Bool.False }
	}
}

target = Fuzz.target_with!({
	name: "convIntToDec",
	generator: IntConv.generator,
	examples: IntConv.examples(Wide.i128, Wide.types.map(|t| IntConv.exact("edges", t, Wide.zero))).concat([
		Fuzz.example({ name: "largest whole Dec", revision: "1", make: || largest(Bool.False, 0) }),
		Fuzz.example({ name: "beyond the largest whole Dec", revision: "1", make: || largest(Bool.False, 1) }),
		Fuzz.example({ name: "most negative whole Dec", revision: "1", make: || largest(Bool.True, 0) }),
		Fuzz.example({ name: "beyond the most negative whole Dec", revision: "1", make: || largest(Bool.True, 1) }),
	]),
	test!,
	show: |input| Str.inspect(input),
}).with_goals(
	shape.map(|o| if (o.fallible) ["${o.name} ok", "${o.name} out of range", "${o.name} largest"] else [o.name]).join()
		.concat(["mutant:unscaled", "mutant:scale off by ten", "mutant:edge rejected", "mutant:product wraps", "mutant:allocating conversion"]),
)
