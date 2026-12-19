app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import HighFloat
import TrigCheck
import TrigRef

## F32 trig is a binary32-only implementation (src/builtins/float_math/f32.zig).
## It documents determinism, not accuracy, and its own tests only allow an
## absolute error of 3e-6. A bit-exact emulation of it was measured against
## binary64 libm: over 1.5 million samples near multiples of pi/2 and across
## magnitudes, and exhaustively over [0.5, 1) for asin and acos. Results
## strayed at most 2 ULP (sin, cos, asin) and 4 ULP (tan, the quotient of
## the two) beyond the one-ULP interval; acos never did. The slack below is
## exactly those bounds, so any extra error fails.
## sin(F32.highest) has bits 3204815283 (0xBF0599B3); cos(F32.highest) is
## 0x3F5A5F96.
width : TrigCheck.Width
width = { name: "F32", format: HighFloat.binary32, slack: { sin: 2, cos: 2, tan: 4, asin: 2, acos: 0 }, golden: [(0x7F7FFFFF, 0xBF0599B3, 0x3F5A5F96)] }

## sin, cos, tan, asin and acos at x, and the odd and even ones at -x, must
## each lie within one ULP of the exact value, meet the IEEE special cases,
## mirror exactly, and allocate nothing.
test! : TrigCheck.Input => Fuzz.Outcome
test! = |input| {
	k = TrigRef.constants()
	bits = TrigCheck.pick(k, width.format, input)
	x = F32.from_bits(bits.to_u32_wrap())
	m = F32.negate(x)
	live = Star.live_alloc_count!()
	{ value: r, stats } = Star.measure!(
		"trig",
		|| {
			sin: F32.sin(x),
			cos: F32.cos(x),
			tan: F32.tan(x),
			asin: F32.asin(x),
			acos: F32.acos(x),
			sin_neg: F32.sin(m),
			cos_neg: F32.cos(m),
			tan_neg: F32.tan(m),
			asin_neg: F32.asin(m),
		},
	)
	if Star.live_alloc_count!() != live {
		crash "F32 trig left a live allocation"
	}
	observed = {
		sin: r.sin.to_bits().to_u64(),
		cos: r.cos.to_bits().to_u64(),
		tan: r.tan.to_bits().to_u64(),
		asin: r.asin.to_bits().to_u64(),
		acos: r.acos.to_bits().to_u64(),
		sin_neg: r.sin_neg.to_bits().to_u64(),
		cos_neg: r.cos_neg.to_bits().to_u64(),
		tan_neg: r.tan_neg.to_bits().to_u64(),
		asin_neg: r.asin_neg.to_bits().to_u64(),
	}
	TrigCheck.verify!(width, k, bits, observed, stats)
	Fuzz.keep
}

sample : U64 -> TrigCheck.Input
sample = |raw| { raw, mode: 0, multiple: 0, nudge: 0, fraction: 0 }

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "zero", revision: "1", make: || sample(0x00000000) }),
		Fuzz.example({ name: "negative-zero", revision: "1", make: || sample(0x80000000) }),
		Fuzz.example({ name: "one", revision: "1", make: || sample(0x3F800000) }),
		Fuzz.example({ name: "minus-one", revision: "1", make: || sample(0xBF800000) }),
		Fuzz.example({ name: "one-half", revision: "1", make: || sample(0x3F000000) }),
		Fuzz.example({ name: "minus-one-half", revision: "1", make: || sample(0xBF000000) }),
		Fuzz.example({ name: "just-above-one", revision: "1", make: || sample(0x3F800001) }),
		Fuzz.example({ name: "just-below-one", revision: "1", make: || sample(0x3F7FFFFF) }),
		Fuzz.example({ name: "golden-highest", revision: "1", make: || sample(0x7F7FFFFF) }),
		Fuzz.example({ name: "huge-1e30", revision: "1", make: || sample(0x7149F2CA) }),
		Fuzz.example({ name: "lowest", revision: "1", make: || sample(0xFF7FFFFF) }),
		Fuzz.example({ name: "least-subnormal", revision: "1", make: || sample(0x00000001) }),
		Fuzz.example({ name: "nan", revision: "1", make: || sample(0x7FC00000) }),
		Fuzz.example({ name: "infinity", revision: "1", make: || sample(0x7F800000) }),
		Fuzz.example({ name: "negative-infinity", revision: "1", make: || sample(0xFF800000) }),
		Fuzz.example({ name: "nearest-half-pi", revision: "1", make: || sample(0x3FC90FDB) }),
		Fuzz.example({ name: "nearest-pi", revision: "1", make: || sample(0x40490FDB) }),
		Fuzz.example({ name: "small-argument", revision: "1", make: || sample(0x3C800000) }),
		Fuzz.example({ name: "tiny", revision: "1", make: || sample(0x2EDBE6FF) }),
		Fuzz.example({ name: "series-edge", revision: "1", make: || sample(0x39800000) }),
		Fuzz.example({ name: "million", revision: "1", make: || sample(0x49742400) }),
		# Three steps below one: sqrt((1 - x) / 2) is irrational, so acos(x)
		# is not a multiple of the spacing of floats near pi/2.
		Fuzz.example({ name: "three-below-one", revision: "1", make: || sample(0x3F7FFFFD) }),
	],
	name: "fdF32Trig",
	generator: TrigCheck.generator(Fuzz.map(Fuzz.f32, |x| x.to_bits().to_u64())),
	test!,
	show: |input| Str.inspect({ input, bits: TrigCheck.pick(TrigRef.constants(), width.format, input) }),
}).with_goals(TrigCheck.goals)
