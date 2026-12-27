app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import Exact
import FloatText
import Probe

## `F32.to_str`, `F64.to_str` and `Str.inspect` of each print the shortest
## decimal that rounds back to the value, closest to it, in the canonical
## spelling `FloatText` describes. The check is exact: every comparison of a
## decimal with the float's rounding interval uses arbitrary-precision
## integers, so the reference never parses or prints a float. Results of up
## to 23 bytes are inline strings and allocate nothing; only F64 reaches 24
## bytes, with one buffer.
##
## `mode` 0 reads raw bits (the low 32 for F32); 1 is the float nearest
## `10^(k - 21)`; 2 is the bottom of a binade, where the rounding interval
## is lopsided; 3 is a short binary fraction `raw % 2^20 / 2^(k % 24)`. All
## but raw bits then move `delta - 2` representable steps.
Input : { mode : U8, raw : U64, k : U8, delta : U8 }

generator : Fuzz.Generator(Input)
generator = { mode: Fuzz.u8_in(0, 3), raw: Fuzz.u64, k: Fuzz.u8_in(0, 59), delta: Fuzz.u8_in(0, 4) }.Fuzz

pow10 : U8 -> U128
pow10 = |n| if (n == 0) 1 else 10 * pow10(n - 1)

step : U64, U8, Exact.Fmt -> U64
step = |b, delta, fmt| {
	magnitude = b.bitwise_and(Exact.low_mask(fmt.total - 1))
	moved = match delta {
		0 => if (magnitude >= 2) magnitude - 2 else magnitude
		1 => if (magnitude >= 1) magnitude - 1 else magnitude
		2 => magnitude
		3 => magnitude + 1
		_ => magnitude + 2
	}
	b.bitwise_and(Exact.sign_bit(Bool.True, fmt)).bitwise_or(moved)
}

bits : Input, Exact.Fmt -> U64
bits = |input, fmt| {
	neg = input.raw.shr_zf_wrap(63) == 1
	match input.mode {
		0 => input.raw.bitwise_and(Exact.low_mask(fmt.total))
		1 => {
			start = if input.k >= 21 {
				Exact.round(neg, pow10(input.k - 21), 0, Bool.False, fmt)
			} else {
				# 2^127 / 10^j, with the remainder as the sticky bit.
				d = pow10(21 - input.k)
				n = (1.U128).shl_wrap(127)
				Exact.round(neg, n // d, -127, n % d != 0, fmt)
			}
			step(start, input.delta, fmt)
		}
		2 => {
			field = input.raw.bitwise_and(Exact.low_mask(fmt.exp_bits))
			start = Exact.sign_bit(neg, fmt).bitwise_or(field.shl_wrap(fmt.frac))
			step(start, input.delta, fmt)
		}
		_ => step(Exact.round(neg, (input.raw % 1_048_576).to_u128(), 0 - (input.k % 24).to_i64(), Bool.False, fmt), input.delta, fmt)
	}
}

budget : U64 -> Probe.Budget
budget = |n| if (n <= 23) Probe.none else { calls: 1, bytes: 64, live: 1 }

kill! : Str, U64, Exact.Fmt, Str, List(U8) => {}
kill! = |goal, b, fmt, got, mutated| {
	if mutated != got.to_utf8() {
		if FloatText.judge(b, fmt, mutated) == Correct {
			crash "${goal} went undetected for bits ${b.to_str()}: ${Str.inspect(mutated)}"
		}
		Star.mark!(goal)
	}
}

render! : Exact.Fmt, U64, (() => Str), (() => Str) => {}
render! = |fmt, b, to_str!, inspect!| {
	before = Star.live_alloc_count!()
	shown = Star.measure!("${fmt.name}.to_str", || to_str!())
	n = shown.value.count_utf8_bytes()
	kept = if (n <= 23) 0 else 1
	Probe.settled!("${fmt.name}.to_str", before, kept)
	text = shown.value.to_utf8()
	Probe.check!("${fmt.name}.to_str", budget(n), shown.stats)
	verdict = FloatText.judge(b, fmt, text)
	if verdict != Correct {
		crash "${fmt.name}.to_str(bits ${b.to_str()}) returned ${Str.inspect(shown.value)}: ${Str.inspect(verdict)}"
	}
	inspect_before = Star.live_alloc_count!()
	inspected = Star.measure!("Str.inspect(${fmt.name})", || inspect!())
	Probe.settled!("Str.inspect(${fmt.name})", inspect_before, kept)
	Probe.check!("Str.inspect(${fmt.name})", budget(n), inspected.stats)
	if inspected.value != shown.value {
		crash "Str.inspect(${fmt.name}) returned ${Str.inspect(inspected.value)}, to_str returned ${Str.inspect(shown.value)}"
	}
	name = fmt.name
	if n == 23 {
		Star.mark!("${name} inline limit")
	}
	if n == 24 {
		Star.mark!("${name} heap boundary")
	}
	match Exact.classify(b, fmt) {
		Nan => {
			Star.mark!("${name} NaN")
			kill!("mutant:NaN sign", b, fmt, shown.value, ['-', 'n', 'a', 'n'])
		}
		Inf(neg) => {
			Star.mark!(if (neg) "${name} negative infinity" else "${name} infinity")
			kill!("mutant:lost sign", b, fmt, shown.value, ['i', 'n', 'f'])
		}
		Num(f) if f.m == 0 => {
			Star.mark!(if (f.neg) "${name} negative zero" else "${name} zero")
			kill!("mutant:lost sign", b, fmt, shown.value, ['0'])
			kill!("mutant:point zero", b, fmt, shown.value, text.concat(['.', '0']))
		}
		Num(f) => {
			x = FloatText.parse(text) ?? crash "accepted text did not parse"
			Star.mark!(if (text.contains('e')) "${name} scientific" else "${name} positional")
			if f.m < (1.U64).shl_wrap(fmt.frac) {
				Star.mark!("${name} subnormal")
			}
			if f.m == (1.U64).shl_wrap(fmt.frac) {
				Star.mark!("${name} binade bottom")
			}
			if x.exp >= 0 and !text.contains('e') {
				Star.mark!("${name} integer")
				kill!("mutant:point zero", b, fmt, shown.value, text.concat(['.', '0']))
			}
			if f.neg {
				kill!("mutant:lost sign", b, fmt, shown.value, text.drop_first(1))
			}
			kill!("mutant:extra digit", b, fmt, shown.value, FloatText.render({ ..x, digits: x.digits * 10 + 1, exp: x.exp - 1 }))
			kill!("mutant:missing digit", b, fmt, shown.value, FloatText.render({ ..x, digits: x.digits // 10, exp: x.exp + 1 }))
			if Exact.compare(2 * x.digits + 1, x.exp, f.m.to_u128(), f.e + 1) != Equal {
				kill!("mutant:last digit up", b, fmt, shown.value, FloatText.render({ ..x, digits: x.digits + 1 }))
			}
			if x.digits > 1 and Exact.compare(2 * x.digits - 1, x.exp, f.m.to_u128(), f.e + 1) != Equal {
				kill!("mutant:last digit down", b, fmt, shown.value, FloatText.render({ ..x, digits: x.digits - 1 }))
			}
			# A `+` in the exponent, or scientific notation everywhere.
			if text.contains('e') and !text.contains('-') {
				Star.mark!("${name} positive exponent")
				point = text.find_first_index(|c| c == 'e') ?? 0
				kill!("mutant:plus exponent", b, fmt, shown.value, text.take_first(point + 1).append('+').concat(text.drop_first(point + 1)))
			}
			if !text.contains('e') {
				ds = text.keep_if(|c| c != '-' and c != '.')
				kill!("mutant:always scientific", b, fmt, shown.value, (if (f.neg) ['-'] else []).concat(ds.take_first(1)).append('e').append('0'))
			}
		}
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.mode > 3 or input.k > 59 or input.delta > 4 {
		return Fuzz.reject
	}
	b32 = bits(input, Exact.f32)
	b64 = bits(input, Exact.f64)
	a = F32.from_bits(b32.to_u32_wrap())
	b = F64.from_bits(b64)
	render!(Exact.f32, b32, || a.to_str(), || Str.inspect(a))
	render!(Exact.f64, b64, || b.to_str(), || Str.inspect(b))
	Fuzz.keep
}

raw : U64 -> Input
raw = |b| { mode: 0, raw: b, k: 0, delta: 2 }

target = Fuzz.target_with!({
	name: "convFloatToStr",
	generator,
	examples: [
		Fuzz.example({ name: "zero", revision: "1", make: || raw(0) }),
		Fuzz.example({ name: "negative zero", revision: "1", make: || raw(0x8000_0000_8000_0000) }),
		Fuzz.example({ name: "NaN", revision: "1", make: || raw(0xFFF8_0000_FFC0_0001) }),
		Fuzz.example({ name: "infinity", revision: "1", make: || raw(0x7FF0_0000_7F80_0000) }),
		Fuzz.example({ name: "negative infinity", revision: "1", make: || raw(0xFFF0_0000_FF80_0000) }),
		Fuzz.example({ name: "a tenth", revision: "1", make: || { mode: 1, raw: 0, k: 20, delta: 2 } }),
		Fuzz.example({ name: "10^15, positional", revision: "1", make: || { mode: 1, raw: 0, k: 36, delta: 2 } }),
		Fuzz.example({ name: "10^16, scientific", revision: "1", make: || { mode: 1, raw: 0, k: 37, delta: 2 } }),
		Fuzz.example({ name: "10^-4, positional", revision: "1", make: || { mode: 1, raw: 0, k: 17, delta: 2 } }),
		Fuzz.example({ name: "10^-5, scientific", revision: "1", make: || { mode: 1, raw: 0, k: 16, delta: 2 } }),
		Fuzz.example({ name: "F64 infinity", revision: "1", make: || raw(0x7FF0_0000_0000_0000) }),
		Fuzz.example({ name: "F64 negative infinity", revision: "1", make: || raw(0xFFF0_0000_0000_0000) }),
		Fuzz.example({ name: "F64 negative zero", revision: "1", make: || raw(0x8000_0000_0000_0000) }),
		Fuzz.example({ name: "F64 binade bottom", revision: "1", make: || raw(0x43B0_0000_0000_0000) }),
		Fuzz.example({ name: "F64 negative smallest normal, 24 bytes", revision: "1", make: || raw(0x8010_0000_0000_0000) }),
		Fuzz.example({ name: "smallest subnormal", revision: "1", make: || raw(0x0000_0000_0000_0001) }),
		Fuzz.example({ name: "smallest normal, 23 bytes", revision: "1", make: || raw(0x0010_0000_0080_0000) }),
		Fuzz.example({ name: "negative smallest normal, 24 bytes", revision: "1", make: || raw(0x8010_0000_8080_0000) }),
		Fuzz.example({ name: "largest finite", revision: "1", make: || raw(0x7FEF_FFFF_7F7F_FFFF) }),
		Fuzz.example({ name: "binade bottom", revision: "1", make: || raw(0x43B0_0000_5D80_0000) }),
		Fuzz.example({ name: "fraction", revision: "1", make: || raw(0x40FE_240C_9FBE_76C9) }),
		Fuzz.example({ name: "just above a power of ten", revision: "1", make: || { mode: 1, raw: 0, k: 24, delta: 3 } }),
	],
	test!,
	show: |input| "${Str.inspect(input)} = F32 bits ${bits(input, Exact.f32).to_str()}, F64 bits ${bits(input, Exact.f64).to_str()}",
}).with_goals(
	["F32", "F64"].map(
		|name| [
			"${name} NaN",
			"${name} infinity",
			"${name} negative infinity",
			"${name} zero",
			"${name} negative zero",
			"${name} scientific",
			"${name} positional",
			"${name} subnormal",
			"${name} binade bottom",
			"${name} integer",
			"${name} positive exponent",
		],
	).join().concat([
		"F64 inline limit",
		"F64 heap boundary",
		"mutant:NaN sign",
		"mutant:lost sign",
		"mutant:point zero",
		"mutant:extra digit",
		"mutant:missing digit",
		"mutant:last digit up",
		"mutant:last digit down",
		"mutant:plus exponent",
		"mutant:always scientific",
	]),
)
