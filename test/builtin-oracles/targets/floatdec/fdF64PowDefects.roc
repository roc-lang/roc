app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import HighFloat
import PowCheck
import PowRef
import OraclePolicy

## Two former F64.pow defects, pinned on their named examples under the
## strict one-ULP contract:
##
## - ieee.zig returned pow(x, -0.5) as 1.0 / @sqrt(x). The root and the
##   division each round, so the result could land one step outside the
##   one-ULP interval that fdlibm's "nearly rounded" pow and every other
##   exponent meet.
## - With a base of magnitude one and |y| above 2^64 (high word over
##   0x43F00000), the ported kernel took fdlibm's "must overflow" branch,
##   because ieee.zig had dropped fdlibm's |x| = 1 special case. pow(-1, y)
##   then returned inf or 0 for these even y instead of 1.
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
	if Star.live_alloc_count!() != live or OraclePolicy.lss_violated(stats.allocs + stats.reallocs + stats.requested_bytes != 0) {
		crash "F64.pow allocated"
	}
	x = base.to_bits()
	y = exponent.to_bits()
	expected = PowRef.expected(format, x, y)
	if !PowCheck.meets(format, 0, expected, value.to_bits()) {
		crash "F64.pow(${x.to_str()} bits, ${y.to_str()} bits) = ${value.to_bits().to_str()} bits, outside the one-ULP interval"
	}
	# F32.pow parity against HighFloat.binary32 for the corresponding 32-bit operands and defect pairs.
	f32_pairs = [
		(base.to_f32_wrap(), exponent.to_f32_wrap()),
		(4.0, -0.5),
		(1.0, 1e20),
		(-1.0, 1e20),
		(-1.0, -1e20),
	]
	for (b32, e32) in f32_pairs {
		x32 = b32.to_bits().to_u64()
		y32 = e32.to_bits().to_u64()
		res32 = Star.measure!("pow F32", || F32.pow(b32, e32))
		if OraclePolicy.lss_violated(res32.stats.allocs + res32.stats.reallocs + res32.stats.requested_bytes != 0) {
			crash "F32.pow allocated"
		}
		exp32 = PowRef.expected(HighFloat.binary32, x32, y32)
		if !PowCheck.meets(HighFloat.binary32, 0, exp32, res32.value.to_bits().to_u64()) {
			crash "F32.pow(${x32.to_str()} bits, ${y32.to_str()} bits) = ${res32.value.to_bits().to_str()} bits, outside the one-ULP interval"
		}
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
