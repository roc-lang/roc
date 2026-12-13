app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import HighFloat
import PowCheck

## The F64 power kernel ports fdlibm's e_pow.c, documented as "nearly rounded"
## and exact for representable integer powers: the one-ULP interval, no slack.
## The one exception is a known defect. ieee.zig computes pow(x, -0.5) as
## 1 / sqrt(x), which rounds twice and lands one step outside the interval
## for about 1.6% of bases. That exponent alone gets one step of slack here;
## fdF64PowDefects keeps the strict assertion. A second known defect,
## pow(-1, y) for huge even y, is rejected; see PowCheck.known_defect.
width : PowCheck.Width
width = { name: "F64", format: HighFloat.binary64, slack: 0, minus_one_defect: Bool.True, reciprocal_root_slack: 1, exact_exponent: 0x4036000000000000 }

## pow(x, y) must meet the IEEE special values exactly and otherwise lie
## within one ULP of the exact power, equal it when it is representable,
## mirror exactly in x for integer y, and allocate nothing.
test! : PowCheck.Input => Fuzz.Outcome
test! = |input| {
	x_bits = PowCheck.base(width.format, input)
	y_bits = PowCheck.exponent(width.format, x_bits, input)
	x = F64.from_bits(x_bits)
	y = F64.from_bits(y_bits)
	if PowCheck.known_defect(width, x_bits, y_bits) {
		return Fuzz.reject
	}
	m = F64.negate(x)
	live = Star.live_alloc_count!()
	{ value: r, stats } = Star.measure!("pow", || { pow: F64.pow(x, y), mirrored: F64.pow(m, y) })
	if Star.live_alloc_count!() != live {
		crash "F64.pow left a live allocation"
	}
	PowCheck.verify!(width, x_bits, y_bits, { pow: r.pow.to_bits(), mirrored: r.mirrored.to_bits() }, stats)
	Fuzz.keep
}

sample : U64, U64 -> PowCheck.Input
sample = |x, y| { base_raw: x, exponent_raw: y, base_mode: 0, exponent_mode: 0, small: 0, fraction: 0 }

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "square-root-of-two", revision: "1", make: || sample(0x4000000000000000, 0x3FE0000000000000) }),
		Fuzz.example({ name: "real-cube-root", revision: "1", make: || sample(0xC020000000000000, 0x3FD5555555555555) }),
		Fuzz.example({ name: "nan-to-the-zero", revision: "1", make: || sample(0x7FF8000000000000, 0x0000000000000000) }),
		Fuzz.example({ name: "one-to-the-nan", revision: "1", make: || sample(0x3FF0000000000000, 0x7FF8000000000000) }),
		Fuzz.example({ name: "minus-one-to-infinity", revision: "1", make: || sample(0xBFF0000000000000, 0x7FF0000000000000) }),
		Fuzz.example({ name: "negative-zero-negative-odd", revision: "1", make: || sample(0x8000000000000000, 0xC008000000000000) }),
		Fuzz.example({ name: "negative-zero-negative-even", revision: "1", make: || sample(0x8000000000000000, 0xC000000000000000) }),
		Fuzz.example({ name: "negative-base-odd", revision: "1", make: || sample(0xC000000000000000, 0x4008000000000000) }),
		Fuzz.example({ name: "exact-power", revision: "1", make: || sample(0x4024000000000000, 0x4036000000000000) }),
		Fuzz.example({ name: "least-subnormal", revision: "1", make: || sample(0x4000000000000000, 0xC090C80000000000) }),
		Fuzz.example({ name: "overflow", revision: "1", make: || sample(0x4000000000000000, 0x4090000000000000) }),
		Fuzz.example({ name: "negative-infinity-negative-odd", revision: "1", make: || sample(0xFFF0000000000000, 0xC008000000000000) }),
		Fuzz.example({ name: "fractional-power", revision: "1", make: || sample(0x3FC999999999999A, 0x400A666666666666) }),
		Fuzz.example({ name: "near-one-huge-exponent", revision: "1", make: || sample(0x3FF0000000000000 + 1, 0x430C6BF526340000) }),
		Fuzz.example({ name: "minus-half", revision: "1", make: || sample(0x4008000000000000, 0xBFE0000000000000) }),
		Fuzz.example({ name: "negative-base-even", revision: "1", make: || sample(0xC008000000000000, 0x4010000000000000) }),
		Fuzz.example({ name: "infinity-to-half", revision: "1", make: || sample(0x7FF0000000000000, 0x3FE0000000000000) }),
		Fuzz.example({ name: "negative-zero-to-half", revision: "1", make: || sample(0x8000000000000000, 0x3FE0000000000000) }),
		Fuzz.example({ name: "negative-infinity-to-half", revision: "1", make: || sample(0xFFF0000000000000, 0x3FE0000000000000) }),
		Fuzz.example({ name: "subnormal-power", revision: "1", make: || sample(0x4000000000000000, 0xC090A80000000000) }),
	],
	name: "fdF64Pow",
	generator: PowCheck.generator(Fuzz.map(Fuzz.f64, F64.to_bits)),
	test!,
	show: |input| {
		x = PowCheck.base(width.format, input)
		Str.inspect({ input, x, y: PowCheck.exponent(width.format, x, input) })
	},
}).with_goals(PowCheck.goals)
