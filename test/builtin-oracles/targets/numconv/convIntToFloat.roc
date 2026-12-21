app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import Exact
import IntConv
import Probe
import Wide

## `to_f32` and `to_f64` of every integer type round the exact value to
## nearest, ties to even, and overflow to infinity. The reference rounds the
## magnitude with integer shifts; it never converts through a float.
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
	u8_f32: s.u8.to_f32(),
	u8_f64: s.u8.to_f64(),
	i8_f32: s.i8.to_f32(),
	i8_f64: s.i8.to_f64(),
	u16_f32: s.u16.to_f32(),
	u16_f64: s.u16.to_f64(),
	i16_f32: s.i16.to_f32(),
	i16_f64: s.i16.to_f64(),
	u32_f32: s.u32.to_f32(),
	u32_f64: s.u32.to_f64(),
	i32_f32: s.i32.to_f32(),
	i32_f64: s.i32.to_f64(),
	u64_f32: s.u64.to_f32(),
	u64_f64: s.u64.to_f64(),
	i64_f32: s.i64.to_f32(),
	i64_f64: s.i64.to_f64(),
	u128_f32: s.u128.to_f32(),
	u128_f64: s.u128.to_f64(),
	i128_f32: s.i128.to_f32(),
	i128_f64: s.i128.to_f64(),
}

Obs : { name : Str, src : Wide.Type, fmt : Exact.Fmt, bits : U64 }

observe : _ -> List(Obs)
observe = |r| [
	{ name: "U8.to_f32", src: Wide.u8, fmt: Exact.f32, bits: r.u8_f32.to_bits().to_u64() },
	{ name: "U8.to_f64", src: Wide.u8, fmt: Exact.f64, bits: r.u8_f64.to_bits() },
	{ name: "I8.to_f32", src: Wide.i8, fmt: Exact.f32, bits: r.i8_f32.to_bits().to_u64() },
	{ name: "I8.to_f64", src: Wide.i8, fmt: Exact.f64, bits: r.i8_f64.to_bits() },
	{ name: "U16.to_f32", src: Wide.u16, fmt: Exact.f32, bits: r.u16_f32.to_bits().to_u64() },
	{ name: "U16.to_f64", src: Wide.u16, fmt: Exact.f64, bits: r.u16_f64.to_bits() },
	{ name: "I16.to_f32", src: Wide.i16, fmt: Exact.f32, bits: r.i16_f32.to_bits().to_u64() },
	{ name: "I16.to_f64", src: Wide.i16, fmt: Exact.f64, bits: r.i16_f64.to_bits() },
	{ name: "U32.to_f32", src: Wide.u32, fmt: Exact.f32, bits: r.u32_f32.to_bits().to_u64() },
	{ name: "U32.to_f64", src: Wide.u32, fmt: Exact.f64, bits: r.u32_f64.to_bits() },
	{ name: "I32.to_f32", src: Wide.i32, fmt: Exact.f32, bits: r.i32_f32.to_bits().to_u64() },
	{ name: "I32.to_f64", src: Wide.i32, fmt: Exact.f64, bits: r.i32_f64.to_bits() },
	{ name: "U64.to_f32", src: Wide.u64, fmt: Exact.f32, bits: r.u64_f32.to_bits().to_u64() },
	{ name: "U64.to_f64", src: Wide.u64, fmt: Exact.f64, bits: r.u64_f64.to_bits() },
	{ name: "I64.to_f32", src: Wide.i64, fmt: Exact.f32, bits: r.i64_f32.to_bits().to_u64() },
	{ name: "I64.to_f64", src: Wide.i64, fmt: Exact.f64, bits: r.i64_f64.to_bits() },
	{ name: "U128.to_f32", src: Wide.u128, fmt: Exact.f32, bits: r.u128_f32.to_bits().to_u64() },
	{ name: "U128.to_f64", src: Wide.u128, fmt: Exact.f64, bits: r.u128_f64.to_bits() },
	{ name: "I128.to_f32", src: Wide.i128, fmt: Exact.f32, bits: r.i128_f32.to_bits().to_u64() },
	{ name: "I128.to_f64", src: Wide.i128, fmt: Exact.f64, bits: r.i128_f64.to_bits() },
]

shape : List(Obs)
shape = observe(convert(sources(0)))

## The value with every bit below the format's precision cleared: what a
## converter that truncates would return.
truncated : Wide.Value, Exact.Fmt -> U64
truncated = |v, fmt| {
	length = Exact.bit_length(v.mag)
	keep = fmt.frac + 1
	m = if (length > keep) v.mag.bitwise_and(U128.highest.shl_wrap(length - keep)) else v.mag
	Exact.round(v.neg, m, 0, Bool.False, fmt)
}

## Exactly halfway between two neighbours of the format.
tie : Wide.Value, Exact.Fmt -> Bool
tie = |v, fmt| {
	length = Exact.bit_length(v.mag)
	keep = fmt.frac + 1
	if length <= keep {
		Bool.False
	} else {
		dropped = length - keep
		v.mag.bitwise_and((1.U128).shl_wrap(dropped) - 1) == (1.U128).shl_wrap(dropped - 1)
	}
}

## The longest magnitude with a low bit set: only these can round.
magnitude_bits : Wide.Type -> U8
magnitude_bits = |t| if (t.signed) t.width - 1 else t.width

kill! : Str, Obs, U64, U64 => {}
kill! = |goal, o, expected, mutated| {
	if mutated != expected {
		if o.bits != expected or mutated == o.bits {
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
	{ value, stats } = Star.measure!("integer to float", || convert(s))
	Probe.check!("integer to float", Probe.none, stats)
	Probe.baseline!("integer to float", before)
	for o in observe(value) {
		v = Wide.from_pattern(p, o.src)
		expected = Exact.round(v.neg, v.mag, 0, Bool.False, o.fmt)
		if o.bits != expected {
			crash "${o.name}(${Wide.show(v)}) returned bits ${o.bits.to_str()}, expected ${expected.to_str()}"
		}
		exact = Exact.bit_length(v.mag) <= o.fmt.frac + 1
		Star.mark!(if (exact) "${o.name} exact" else "${o.name} rounded")
		if o.bits == Exact.infinity(Bool.False, o.fmt) {
			Star.mark!("${o.name} overflow")
			# Saturating to the largest finite value instead of infinity.
			kill!("mutant:saturate", o, expected, Exact.infinity(Bool.False, o.fmt) - 1)
		}
		if tie(v, o.fmt) {
			Star.mark!("${o.fmt.name} tie")
			kill!("mutant:ties away", o, expected, Exact.round(v.neg, v.mag + 1, 0, Bool.False, o.fmt))
		}
		kill!("mutant:truncate", o, expected, truncated(v, o.fmt))
		if o.fmt == Exact.f32 {
			# Rounding through F64 first rounds twice.
			through = match Exact.classify(Exact.round(v.neg, v.mag, 0, Bool.False, Exact.f64), Exact.f64) {
				Num(f) => Exact.round(f.neg, U64.to_u128(f.m), f.e, Bool.False, Exact.f32)
				_ => expected
			}
			kill!("mutant:double rounding", o, expected, through)
		}
	}
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

edge : Bool, U8, U8 -> IntConv.Input
edge = |neg, k, delta| IntConv.edge(neg, k, delta)

raw : U64, U64 -> IntConv.Input
raw = |hi, lo| { mode: 0, hi, lo, k: 0, delta: 0, neg: Bool.False }

target = Fuzz.target_with!({
	name: "convIntToFloat",
	generator: IntConv.generator,
	examples: [
		Fuzz.example({ name: "zero", revision: "1", make: || IntConv.smallest(Bool.False, 0) }),
		Fuzz.example({ name: "minus one", revision: "1", make: || IntConv.smallest(Bool.True, 1) }),
		Fuzz.example({ name: "F32 exact limit", revision: "1", make: || edge(Bool.False, 24, 2) }),
		Fuzz.example({ name: "F32 tie to even below", revision: "1", make: || raw(0, 0x0100_0001) }),
		Fuzz.example({ name: "F32 tie to even above", revision: "1", make: || raw(0, 0x0100_0003) }),
		Fuzz.example({ name: "F64 tie to even below", revision: "1", make: || raw(0, 0x0020_0000_0000_0001) }),
		Fuzz.example({ name: "F64 tie to even above", revision: "1", make: || raw(0, 0x0020_0000_0000_0003) }),
		Fuzz.example({ name: "double rounding", revision: "1", make: || raw(0, 0x0040_0000_4000_0001) }),
		Fuzz.example({ name: "all ones", revision: "1", make: || raw(U64.highest, U64.highest) }),
		Fuzz.example({ name: "F32 overflow tie", revision: "1", make: || raw(0xFFFF_FF80_0000_0000, 0) }),
		Fuzz.example({ name: "below F32 overflow tie", revision: "1", make: || raw(0xFFFF_FF7F_FFFF_FFFF, U64.highest) }),
		Fuzz.example({ name: "sign bit", revision: "1", make: || raw(0x8000_0000_0000_0000, 0) }),
		Fuzz.example({ name: "below sign bit", revision: "1", make: || raw(0x7FFF_FFFF_FFFF_FFFF, U64.highest) }),
		Fuzz.example({ name: "U64 maximum", revision: "1", make: || raw(0, U64.highest) }),
	],
	test!,
	show: |input| Str.inspect(input),
}).with_goals(
	shape.map(|o| if (magnitude_bits(o.src) > o.fmt.frac + 1) ["${o.name} exact", "${o.name} rounded"] else ["${o.name} exact"]).join()
		.concat(["U128.to_f32 overflow", "F32 tie", "F64 tie", "mutant:saturate", "mutant:ties away", "mutant:truncate", "mutant:double rounding", "mutant:allocating conversion"]),
)
