import pf.Fuzz
import pf.Star
import BigNat
import HighFloat
import TrigRef
import OraclePolicy

## The shared property of the F32 and F64 trigonometric targets. Floats
## travel as their bits widened to U64, so one checker serves both widths.
TrigCheck :: {}.{

	## One composed argument: raw bits, or a magnitude class built from the
	## other fields. See `pick`.
	Input : { raw : U64, mode : U8, multiple : U32, nudge : I8, fraction : U64 }

	generator : Fuzz.Generator(U64) -> Fuzz.Generator(Input)
	generator = |raw| {
		raw,
		mode: Fuzz.u8_in(0, 8),
		multiple: Fuzz.u32,
		nudge: Fuzz.i8,
		fraction: Fuzz.u64,
	}.Fuzz

	## The results of every function at x, and of the odd and even
	## functions at -x.
	Observed : { sin : U64, cos : U64, tan : U64, asin : U64, acos : U64, sin_neg : U64, cos_neg : U64, tan_neg : U64, asin_neg : U64 }

	Expectation : [Bits(U64), NaN, Value(HighFloat.Approx)]

	Expected : { sin : Expectation, cos : Expectation, tan : Expectation, asin : Expectation, acos : Expectation }

	Failure : [Correct, WrongSin, WrongCos, WrongTan, WrongAsin, WrongAcos, WrongSymmetry, Allocated]

	## The float bits one ordered step from `bits`, `steps` times.
	step : HighFloat.Format, U64, I64 -> U64
	step = |format, bits, steps| {
		target = HighFloat.ordered(format, bits).plus_wrap(steps)
		magnitude = (if (target < 0) 0 - target else target).to_u64_wrap().min(format.infinity - 1)
		if (target < 0) magnitude.bitwise_or(format.sign_bit) else magnitude
	}

	## Bits with the given biased exponent, random fraction and sign.
	with_exponent : HighFloat.Format, U64, I64, I32 -> U64
	with_exponent = |format, fraction, nudge, biased| {
		fraction_bits = (format.precision - 1)
		mask = (1.U64).shl_wrap(fraction_bits) - 1
		sign = if (nudge < 0) format.sign_bit else 0
		sign.bitwise_or(biased.to_u64_wrap().shl_wrap(fraction_bits)).bitwise_or(fraction.bitwise_and(mask))
	}

	in_range : U64, I32, I32 -> I32
	in_range = |fraction, low, high| low + (fraction.shr_zf_wrap(40) % (high - low + 1).to_u64_wrap()).to_i32_wrap()

	## Compose the argument: raw bits; a float next to a multiple of pi/2,
	## up to 2^71; a tiny, moderate, huge, or subnormal magnitude; a value
	## inside [-1, 1]; or a float next to +-1 or +-1/2.
	pick : TrigRef.Constants, HighFloat.Format, Input -> U64
	pick = |k, format, { raw, mode, multiple, nudge, fraction }| {
		bias = format.bias
		n = nudge.to_i64()
		one = HighFloat.round(format, HighFloat.one, Nearest)
		sign = if (fraction.bitwise_and(1) == 1) format.sign_bit else 0
		bits = match mode {
			0 => raw
			1 => {
				count = HighFloat.scale(HighFloat.from_u128(multiple.to_u128()), (fraction % 40).to_i32_wrap())
				step(format, HighFloat.round(format, HighFloat.mul(count, k.half_pi), Nearest), n)
			}
			2 => with_exponent(format, raw, n, in_range(fraction, bias - 60, bias - 1))
			3 => with_exponent(format, raw, n, in_range(fraction, bias - 8, bias + 3))
			4 => with_exponent(format, raw, n, in_range(fraction, bias + 20, 2 * bias))
			5 => with_exponent(format, raw, n, in_range(fraction, bias - 30, bias - 1))
			6 => sign.bitwise_or(step(format, one, 0 - (if (n < 0) 0 - n else n)))
			7 => sign.bitwise_or(step(format, HighFloat.round(format, TrigRef.half, Nearest), n))
			_ => with_exponent(format, raw, n, 0)
		}
		# Decoded inputs carry any U64 in `raw`; keep only the format's bits.
		bits.bitwise_and(HighFloat.width_mask(format))
	}

	expected : TrigRef.Constants, HighFloat.Format, U64 -> Expected
	expected = |k, format, x| {
		magnitude = x.bitwise_and(format.sign_bit - 1)
		one = HighFloat.round(format, HighFloat.one, Nearest)
		nan = HighFloat.is_nan(format, x)
		finite = magnitude < format.infinity
		in_domain = !nan and magnitude <= one
		# Below 2^-(precision / 2 + 2) the cubic terms of sin, tan and asin
		# are under 2^-(precision + 3) relative and cos's quadratic term is
		# under 2^-(precision + 4), so the correctly rounded results are x
		# and 1 exactly. Every implementation returns them directly there
		# (fdlibm below 2^-27 for binary64, the binary32 kernels below
		# 2^-12), and a one-ULP allowance would wrongly admit 0 for the
		# least subnormal.
		tiny = magnitude < HighFloat.round(format, HighFloat.power_of_two(0 - (format.precision.to_i32() // 2 + 2)), Nearest)
		{
			sin: if (!finite) NaN else if (tiny) Bits(x) else Value(TrigRef.sin(k, format, x)),
			cos: if (!finite) NaN else if (tiny) Bits(one) else Value(TrigRef.cos(k, format, x)),
			tan: if (!finite) NaN else if (tiny) Bits(x) else Value(TrigRef.tan(k, format, x)),
			asin: if (!in_domain) NaN else if (tiny) Bits(x) else Value(TrigRef.asin(k, format, x)),
			acos: if (!in_domain) NaN else if (x == one) Bits(0) else Value(TrigRef.acos(k, format, x)),
		}
	}

	## A result meets its expectation: the exact bits; any NaN; or a float
	## with the reference's sign within one ULP of the exact value, as the
	## reference's error interval allows, widened by `slack` ULP.
	meets : HighFloat.Format, I64, Expectation, U64 -> Bool
	meets = |format, slack, expectation, bits|
		match expectation {
			Bits(b) => bits == b
			NaN => HighFloat.is_nan(format, bits)
			Value(approx) => {
				range = HighFloat.allowed(format, approx)
				position = HighFloat.ordered(format, bits)
				sign_ok = approx.value.mant == 0 or (bits.bitwise_and(format.sign_bit) != 0) == approx.value.negative
				!HighFloat.is_nan(format, bits) and sign_ok and position >= range.low - slack and position <= range.high + slack
			}
		}

	## sin, tan and asin are odd and cos is even; each implementation
	## evaluates them on the magnitude, so the mirrored results are exact.
	mirrored : HighFloat.Format, U64, U64, Bool -> Bool
	mirrored = |format, at_x, at_minus_x, odd|
		if HighFloat.is_nan(format, at_x) {
			HighFloat.is_nan(format, at_minus_x)
		} else {
			at_minus_x == (if (odd) at_x.bitwise_xor(format.sign_bit) else at_x)
		}

	## Extra ULP each function may stray beyond its one-ULP interval.
	Slack : { sin : I64, cos : I64, tan : I64, asin : I64, acos : I64 }

	judge : HighFloat.Format, Slack, Expected, Observed, U64 -> Failure
	judge = |format, slack, e, o, allocations|
		if allocations != 0 {
			Allocated
		} else if !meets(format, slack.sin, e.sin, o.sin) {
			WrongSin
		} else if !meets(format, slack.cos, e.cos, o.cos) {
			WrongCos
		} else if !meets(format, slack.tan, e.tan, o.tan) {
			WrongTan
		} else if !meets(format, slack.asin, e.asin, o.asin) {
			WrongAsin
		} else if !meets(format, slack.acos, e.acos, o.acos) {
			WrongAcos
		} else if !(mirrored(format, o.sin, o.sin_neg, Bool.True) and mirrored(format, o.cos, o.cos_neg, Bool.False) and mirrored(format, o.tan, o.tan_neg, Bool.True) and mirrored(format, o.asin, o.asin_neg, Bool.True)) {
			WrongSymmetry
		} else {
			Correct
		}

	## pi's first 256 fractional bits, hexadecimal digits from the
	## published expansion (the Blowfish initialisation constants).
	golden_pi_fraction : (U128, U128)
	golden_pi_fraction = (0x243F6A8885A308D313198A2E03707344, 0xA4093822299F31D0082EFA98EC4E6C89)

	## Machin's pi agrees with the published digits in the bits above its
	## stated error.
	pi_agrees : TrigRef.Constants -> Bool
	pi_agrees = |k| {
		# pi/2 * 2^1200 >> 945 = pi * 2^254: two integer bits and the top
		# 254 fraction bits.
		top = BigNat.shr(k.half_pi_bits, 945)
		(hi, lo) = golden_pi_fraction
		expected_hi = (0xC000_0000_0000_0000_0000_0000_0000_0000.U128).bitwise_or(hi.shr_zf_wrap(2))
		expected_lo = lo.shr_zf_wrap(2).bitwise_or(hi.shl_wrap(126))
		actual_lo = BigNat.low_u128(top)
		actual_hi = BigNat.low_u128(BigNat.shr(top, 128))
		actual_hi == expected_hi and actual_lo.shr_zf_wrap(8) == expected_lo.shr_zf_wrap(8)
	}

	Width : { name : Str, format : HighFloat.Format, slack : Slack, golden : List((U64, U64, U64)) }

	mutant! : Width, Str, Expected, Observed, Failure => {}
	mutant! = |width, goal, e, faulty, failure| {
		if judge(width.format, width.slack, e, faulty, 0) != failure {
			crash "${width.name} ${goal} went undetected"
		}
		Star.mark!(goal)
	}

	## Check one observation and, on named arguments, the witnesses that
	## the checker rejects realistic faults.
	verify! : Width, TrigRef.Constants, U64, Observed, Star.Stats => {}
	verify! = |width, k, x, o, stats| {
		format = width.format
		if !pi_agrees(k) {
			crash "Machin's pi disagrees with the published digits"
		}
		Star.mark!("machin pi")
		e = expected(k, format, x)
		failure = judge(format, width.slack, e, o, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes))
		if failure != Correct {
			crash "${width.name} trig ${Str.inspect(failure)} at bits ${x.to_str()}: ${Str.inspect(o)}"
		}
		for (argument, sin_bits, cos_bits) in width.golden {
			if x == argument {
				if HighFloat.round(format, TrigRef.sin(k, format, x).value, Nearest) != sin_bits or HighFloat.round(format, TrigRef.cos(k, format, x).value, Nearest) != cos_bits {
					crash "the reference model disagrees with a published value at bits ${x.to_str()}"
				}
				Star.mark!("golden")
				mutant!(width, "mutant:sin-for-cos", e, { ..o, sin: o.cos }, WrongSin)
				mutant!(width, "mutant:two-ulp-sin", e, { ..o, sin: step(format, sin_bits, 2 + width.slack.sin) }, WrongSin)
				mutant!(width, "mutant:two-ulp-cos", e, { ..o, cos: step(format, cos_bits, -2 - width.slack.cos) }, WrongCos)
			}
		}
		magnitude = x.bitwise_and(format.sign_bit - 1)
		one = HighFloat.round(format, HighFloat.one, Nearest)
		if x == format.sign_bit {
			Star.mark!("negative zero")
			mutant!(width, "mutant:sin-loses-zero-sign", e, { ..o, sin: 0 }, WrongSin)
			mutant!(width, "mutant:asin-loses-zero-sign", e, { ..o, asin: 0 }, WrongAsin)
			mutant!(width, "mutant:cos-of-zero-not-one", e, { ..o, cos: step(format, one, -1) }, WrongCos)
		}
		if x == format.infinity {
			Star.mark!("infinity")
			mutant!(width, "mutant:sin-of-infinity", e, { ..o, sin: 0 }, WrongSin)
			mutant!(width, "mutant:tan-of-infinity", e, { ..o, tan: 0 }, WrongTan)
		}
		if HighFloat.is_nan(format, x) {
			Star.mark!("NaN")
			mutant!(width, "mutant:cos-of-nan", e, { ..o, cos: one }, WrongCos)
		}
		if x == step(format, one, 1) {
			Star.mark!("just above one")
			mutant!(width, "mutant:asin-clamps", e, { ..o, asin: HighFloat.round(format, TrigRef.asin(k, format, one).value, Nearest) }, WrongAsin)
			mutant!(width, "mutant:acos-clamps", e, { ..o, acos: 0 }, WrongAcos)
		}
		if x == one {
			Star.mark!("one")
			mutant!(width, "mutant:acos-negative-zero", e, { ..o, acos: format.sign_bit }, WrongAcos)
		}
		if x == one.bitwise_or(format.sign_bit) {
			Star.mark!("minus one")
			mutant!(width, "mutant:acos-of-minus-one", e, { ..o, acos: o.acos.bitwise_xor(format.sign_bit) }, WrongAcos)
			mutant!(width, "mutant:asin-of-minus-one-low", e, { ..o, asin: step(format, o.asin, 2 + width.slack.asin) }, WrongAsin)
		}
		# The float nearest pi/2: tan is huge but finite and positive.
		if x == HighFloat.round(format, k.half_pi, Nearest) {
			Star.mark!("nearest half pi")
			mutant!(width, "mutant:tan-sign", e, { ..o, tan: o.tan.bitwise_xor(format.sign_bit) }, WrongTan)
			mutant!(width, "mutant:tan-infinite", e, { ..o, tan: format.infinity }, WrongTan)
		}
		# tan(x) - x is about x^3 / 3, far above one ULP of x here.
		small = HighFloat.round(format, HighFloat.power_of_two(-6), Nearest)
		if x == small {
			Star.mark!("small argument")
			mutant!(width, "mutant:tan-linear", e, { ..o, tan: x }, WrongTan)
			mutant!(width, "mutant:sin-linear", e, { ..o, sin: x }, WrongSin)
			mutant!(width, "mutant:asin-linear", e, { ..o, asin: x }, WrongAsin)
		}
		if x == HighFloat.round(format, TrigRef.half, Nearest) {
			Star.mark!("one half")
			mutant!(width, "mutant:acos-as-asin", e, { ..o, acos: o.asin }, WrongAcos)
			mutant!(width, "mutant:sin-even", e, { ..o, sin_neg: o.sin }, WrongSymmetry)
		}
		if magnitude == 1 {
			Star.mark!("least subnormal")
			mutant!(width, "mutant:sin-flushes", e, { ..o, sin: 0 }, WrongSin)
		}
		if magnitude > one and magnitude < format.infinity {
			Star.mark!("outside the inverse domain")
		}
		if judge(format, width.slack, e, o, 1) != Allocated {
			crash "an allocation went undetected"
		}
		Star.mark!("mutant:allocates")
	}

	goals : List(Str)
	goals = [
		"trig",
		"machin pi",
		"golden",
		"negative zero",
		"infinity",
		"NaN",
		"just above one",
		"one",
		"minus one",
		"nearest half pi",
		"small argument",
		"one half",
		"least subnormal",
		"outside the inverse domain",
		"mutant:sin-for-cos",
		"mutant:two-ulp-sin",
		"mutant:two-ulp-cos",
		"mutant:sin-loses-zero-sign",
		"mutant:asin-loses-zero-sign",
		"mutant:cos-of-zero-not-one",
		"mutant:sin-of-infinity",
		"mutant:tan-of-infinity",
		"mutant:cos-of-nan",
		"mutant:asin-clamps",
		"mutant:acos-clamps",
		"mutant:acos-negative-zero",
		"mutant:acos-of-minus-one",
		"mutant:asin-of-minus-one-low",
		"mutant:tan-sign",
		"mutant:tan-infinite",
		"mutant:tan-linear",
		"mutant:sin-linear",
		"mutant:asin-linear",
		"mutant:acos-as-asin",
		"mutant:sin-even",
		"mutant:sin-flushes",
		"mutant:allocates",
	]
}
