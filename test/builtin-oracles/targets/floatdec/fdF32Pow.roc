app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import HighFloat
import PowCheck

## The F32 power kernel ports fdlibm's e_powf.c in binary32. The compiler's
## own test ("F32 power stays within one ULP of high-precision oracles",
## src/builtins/float_math/f32.zig) allows a result one step from the
## correctly rounded bits. That is at most one step beyond the one-ULP
## interval, hence a slack of 1.
width : PowCheck.Width
width = { name: "F32", format: HighFloat.binary32, slack: 1, minus_one_defect: Bool.False, reciprocal_root_slack: 0, exact_exponent: 0x41200000 }

## pow(x, y) must meet the IEEE special values exactly and otherwise lie
## within one ULP of the exact power, equal it when it is representable,
## mirror exactly in x for integer y, and allocate nothing.
test! : PowCheck.Input => Fuzz.Outcome
test! = |input| {
	x_bits = PowCheck.base(width.format, input)
	y_bits = PowCheck.exponent(width.format, x_bits, input)
	x = F32.from_bits(x_bits.to_u32_wrap())
	y = F32.from_bits(y_bits.to_u32_wrap())
	if PowCheck.known_defect(width, x_bits, y_bits) {
		return Fuzz.reject
	}
	m = F32.negate(x)
	live = Star.live_alloc_count!()
	{ value: r, stats } = Star.measure!("pow", || { pow: F32.pow(x, y), mirrored: F32.pow(m, y) })
	if Star.live_alloc_count!() != live {
		crash "F32.pow left a live allocation"
	}
	PowCheck.verify!(width, x_bits, y_bits, { pow: r.pow.to_bits().to_u64(), mirrored: r.mirrored.to_bits().to_u64() }, stats)
	Fuzz.keep
}

sample : U64, U64 -> PowCheck.Input
sample = |x, y| { base_raw: x, exponent_raw: y, base_mode: 0, exponent_mode: 0, small: 0, fraction: 0 }

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "square-root-of-two", revision: "1", make: || sample(0x40000000, 0x3F000000) }),
		Fuzz.example({ name: "real-cube-root", revision: "1", make: || sample(0xC1000000, 0x3EAAAAAB) }),
		Fuzz.example({ name: "nan-to-the-zero", revision: "1", make: || sample(0x7FC00000, 0x00000000) }),
		Fuzz.example({ name: "one-to-the-nan", revision: "1", make: || sample(0x3F800000, 0x7FC00000) }),
		Fuzz.example({ name: "minus-one-to-infinity", revision: "1", make: || sample(0xBF800000, 0x7F800000) }),
		Fuzz.example({ name: "negative-zero-negative-odd", revision: "1", make: || sample(0x80000000, 0xC0400000) }),
		Fuzz.example({ name: "negative-zero-negative-even", revision: "1", make: || sample(0x80000000, 0xC0000000) }),
		Fuzz.example({ name: "negative-base-odd", revision: "1", make: || sample(0xC0000000, 0x40400000) }),
		Fuzz.example({ name: "exact-power", revision: "1", make: || sample(0x41200000, 0x41200000) }),
		Fuzz.example({ name: "least-subnormal", revision: "1", make: || sample(0x40000000, 0xC3150000) }),
		Fuzz.example({ name: "overflow", revision: "1", make: || sample(0x40000000, 0x43000000) }),
		Fuzz.example({ name: "negative-infinity-negative-odd", revision: "1", make: || sample(0xFF800000, 0xC0400000) }),
		Fuzz.example({ name: "fractional-power", revision: "1", make: || sample(0x3E4CCCCD, 0x40533333) }),
		Fuzz.example({ name: "near-one-huge-exponent", revision: "1", make: || sample(0x3F800000 + 1, 0x58635FA9) }),
		Fuzz.example({ name: "minus-half", revision: "1", make: || sample(0x40400000, 0xBF000000) }),
		Fuzz.example({ name: "negative-base-even", revision: "1", make: || sample(0xC0400000, 0x40800000) }),
		Fuzz.example({ name: "infinity-to-half", revision: "1", make: || sample(0x7F800000, 0x3F000000) }),
		Fuzz.example({ name: "negative-zero-to-half", revision: "1", make: || sample(0x80000000, 0x3F000000) }),
		Fuzz.example({ name: "negative-infinity-to-half", revision: "1", make: || sample(0xFF800000, 0x3F000000) }),
		Fuzz.example({ name: "subnormal-power", revision: "1", make: || sample(0x40000000, 0xC30D0000) }),
	],
	name: "fdF32Pow",
	generator: PowCheck.generator(Fuzz.map(Fuzz.f32, |x| x.to_bits().to_u64())),
	test!,
	show: |input| {
		x = PowCheck.base(width.format, input)
		Str.inspect({ input, x, y: PowCheck.exponent(width.format, x, input) })
	},
}).with_goals(PowCheck.goals)
