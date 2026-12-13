app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import HighFloat
import PowCheck
import PowRef

## F64.pow defects under the strict one-ULP contract, pinned on named
## examples. A known one is isolated here so fdF64Pow stays green; this
## target fails on its examples until the builtin is fixed:
##
## - Fixed: ieee.zig returned pow(x, -0.5) as 1.0 / @sqrt(x). The root and
##   the division each round, so the result could land one step outside the
##   one-ULP interval that fdlibm's "nearly rounded" pow and every other
##   exponent meet.
## - With a base of magnitude one and |y| above 2^64 (high word over
##   0x43F00000), the ported kernel takes fdlibm's "must overflow" branch,
##   because ieee.zig dropped fdlibm's |x| = 1 special case. pow(-1, y)
##   then returns inf or 0 for these even y instead of 1.
format : HighFloat.Format
format = HighFloat.binary64

Input := { base : F64, exponent : F64 }.{
	parser_for : _
	encoder_for : _
	generator_for = |_| { base: Fuzz.f64, exponent: Fuzz.f64 }.Fuzz
}

test! : Input => Fuzz.Outcome
test! = |{ base, exponent }| {
	live = Star.live_alloc_count!()
	{ value, stats } = Star.measure!("pow", || F64.pow(base, exponent))
	if Star.live_alloc_count!() != live or stats.allocs + stats.reallocs + stats.requested_bytes != 0 {
		crash "F64.pow allocated"
	}
	x = base.to_bits()
	y = exponent.to_bits()
	expected = PowRef.expected(format, x, y)
	if !PowCheck.meets(format, 0, expected, value.to_bits()) {
		crash "F64.pow(${x.to_str()} bits, ${y.to_str()} bits) = ${value.to_bits().to_str()} bits, outside the one-ULP interval"
	}
	Star.mark!("pow")
	if x == F64.to_bits(4.0) and y == F64.to_bits(-0.5) {
		if PowCheck.meets(format, 0, expected, value.to_bits() + 2) {
			crash "mutant:pow-two-ulp went undetected"
		}
		Star.mark!("mutant:pow-two-ulp")
	}
	Fuzz.keep
}

case : F64, F64 -> Input
case = |base, exponent| Input.{ base, exponent }

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "reciprocal-root-of-four", revision: "1", make: || case(4.0, -0.5) }),
		Fuzz.example({ name: "one-to-a-huge-power", revision: "1", make: || case(1.0, 1e20) }),
		Fuzz.example({ name: "reciprocal-root-a", revision: "1", make: || case(F64.from_bits(0x3F97F42F2784DEA4), -0.5) }),
		Fuzz.example({ name: "reciprocal-root-b", revision: "1", make: || case(F64.from_bits(0x3A32FEDA9BCCB054), -0.5) }),
		Fuzz.example({ name: "reciprocal-root-c", revision: "1", make: || case(F64.from_bits(0x3A125C1778737C88), -0.5) }),
		Fuzz.example({ name: "minus-one-to-a-huge-power", revision: "1", make: || case(-1.0, 1e20) }),
		Fuzz.example({ name: "minus-one-to-a-huge-negative-power", revision: "1", make: || case(-1.0, -1e20) }),
	],
	name: "fdF64PowDefects",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |{ base, exponent }| Str.inspect((base.to_bits(), exponent.to_bits())),
}).with_goals(["pow", "mutant:pow-two-ulp"])
