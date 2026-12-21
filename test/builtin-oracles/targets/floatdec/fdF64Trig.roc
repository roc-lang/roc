app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import HighFloat
import TrigCheck
import TrigRef

## F64 sin, cos and tan port musl's fdlibm-derived kernels, and asin and acos
## are Zig's ports of fdlibm. The fdlibm readme calls sin and cos "below one
## ulp" and gives tan (k_tan.c 5.3) a worst error of 0.96 ulp. asin and acos
## come from the same kernels and are held to the same one-ULP interval,
## with no slack.
## sin(1e22) = -0.8522008497671888 and cos(1e22) = 0.5232147853951389 are the
## published 16-digit values. The sine reads back as the correctly rounded
## binary64. The cosine's true value lies above the midpoint between
## 0x3FE0BE2CEF01C8F3 (what the 16 digits read back as) and
## 0x3FE0BE2CEF01C8F4, so the correctly rounded binary64 is the latter, as
## glibc's correctly rounded cos also returns.
width : TrigCheck.Width
width = { name: "F64", format: HighFloat.binary64, slack: { sin: 0, cos: 0, tan: 0, asin: 0, acos: 0 }, golden: [(0x4480F0CF064DD592, 0xBFEB453AB76BF397, 0x3FE0BE2CEF01C8F4)] }

## sin, cos, tan, asin and acos at x, and the odd and even ones at -x, must
## each lie within one ULP of the exact value, meet the IEEE special cases,
## mirror exactly, and allocate nothing.
test! : TrigCheck.Input => Fuzz.Outcome
test! = |input| {
	k = TrigRef.constants()
	bits = TrigCheck.pick(k, width.format, input)
	x = F64.from_bits(bits)
	m = F64.negate(x)
	live = Star.live_alloc_count!()
	{ value: r, stats } = Star.measure!(
		"trig",
		|| {
			sin: F64.sin(x),
			cos: F64.cos(x),
			tan: F64.tan(x),
			asin: F64.asin(x),
			acos: F64.acos(x),
			sin_neg: F64.sin(m),
			cos_neg: F64.cos(m),
			tan_neg: F64.tan(m),
			asin_neg: F64.asin(m),
		},
	)
	if Star.live_alloc_count!() != live {
		crash "F64 trig left a live allocation"
	}
	observed = {
		sin: r.sin.to_bits(),
		cos: r.cos.to_bits(),
		tan: r.tan.to_bits(),
		asin: r.asin.to_bits(),
		acos: r.acos.to_bits(),
		sin_neg: r.sin_neg.to_bits(),
		cos_neg: r.cos_neg.to_bits(),
		tan_neg: r.tan_neg.to_bits(),
		asin_neg: r.asin_neg.to_bits(),
	}
	TrigCheck.verify!(width, k, bits, observed, stats)
	Fuzz.keep
}

sample : U64 -> TrigCheck.Input
sample = |raw| { raw, mode: 0, multiple: 0, nudge: 0, fraction: 0 }

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "zero", revision: "1", make: || sample(0x0000000000000000) }),
		Fuzz.example({ name: "negative-zero", revision: "1", make: || sample(0x8000000000000000) }),
		Fuzz.example({ name: "one", revision: "1", make: || sample(0x3FF0000000000000) }),
		Fuzz.example({ name: "minus-one", revision: "1", make: || sample(0xBFF0000000000000) }),
		Fuzz.example({ name: "one-half", revision: "1", make: || sample(0x3FE0000000000000) }),
		Fuzz.example({ name: "minus-one-half", revision: "1", make: || sample(0xBFE0000000000000) }),
		Fuzz.example({ name: "just-above-one", revision: "1", make: || sample(0x3FF0000000000001) }),
		Fuzz.example({ name: "just-below-one", revision: "1", make: || sample(0x3FEFFFFFFFFFFFFF) }),
		Fuzz.example({ name: "golden-1e22", revision: "1", make: || sample(0x4480F0CF064DD592) }),
		Fuzz.example({ name: "huge-1e300", revision: "1", make: || sample(0x7E37E43C8800759C) }),
		Fuzz.example({ name: "highest", revision: "1", make: || sample(0x7FEFFFFFFFFFFFFF) }),
		Fuzz.example({ name: "lowest", revision: "1", make: || sample(0xFFEFFFFFFFFFFFFF) }),
		Fuzz.example({ name: "least-subnormal", revision: "1", make: || sample(0x0000000000000001) }),
		Fuzz.example({ name: "nan", revision: "1", make: || sample(0x7FF8000000000000) }),
		Fuzz.example({ name: "infinity", revision: "1", make: || sample(0x7FF0000000000000) }),
		Fuzz.example({ name: "negative-infinity", revision: "1", make: || sample(0xFFF0000000000000) }),
		Fuzz.example({ name: "nearest-half-pi", revision: "1", make: || sample(0x3FF921FB54442D18) }),
		Fuzz.example({ name: "nearest-pi", revision: "1", make: || sample(0x400921FB54442D18) }),
		Fuzz.example({ name: "small-argument", revision: "1", make: || sample(0x3F90000000000000) }),
		Fuzz.example({ name: "tiny-1e-10", revision: "1", make: || sample(0x3DDB7CDFD9D7BDBB) }),
		Fuzz.example({ name: "series-edge", revision: "1", make: || sample(0x3E40000000000000) }),
		Fuzz.example({ name: "million", revision: "1", make: || sample(0x412E848000000000) }),
		# Three steps below one: sqrt((1 - x) / 2) is irrational, so acos(x)
		# is not a multiple of the spacing of floats near pi/2.
		Fuzz.example({ name: "three-below-one", revision: "1", make: || sample(0x3FEFFFFFFFFFFFFD) }),
	],
	name: "fdF64Trig",
	generator: TrigCheck.generator(Fuzz.map(Fuzz.f64, F64.to_bits)),
	test!,
	show: |input| Str.inspect({ input, bits: TrigCheck.pick(TrigRef.constants(), width.format, input) }),
}).with_goals(TrigCheck.goals)
