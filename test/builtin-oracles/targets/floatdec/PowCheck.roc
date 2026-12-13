import pf.Fuzz
import pf.Star
import HighFloat
import PowRef

## The shared property of the F32 and F64 `pow` targets, on float bits
## widened to U64.
PowCheck :: {}.{
	Input : { base_raw : U64, exponent_raw : U64, base_mode : U8, exponent_mode : U8, small : I8, fraction : U64 }

	generator : Fuzz.Generator(U64) -> Fuzz.Generator(Input)
	generator = |raw| {
		base_raw: raw,
		exponent_raw: raw,
		base_mode: Fuzz.u8_in(0, 6),
		exponent_mode: Fuzz.u8_in(0, 6),
		small: Fuzz.i8,
		fraction: Fuzz.u64,
	}.Fuzz

	## pow(x, y), and pow(-x, y), whose magnitude is the same for integer y.
	Observed : { pow : U64, mirrored : U64 }

	Failure : [Correct, WrongPow, WrongMirror, Allocated]

	step : HighFloat.Format, U64, I64 -> U64
	step = |format, bits, steps| {
		target = HighFloat.ordered(format, bits).plus_wrap(steps)
		magnitude = (if (target < 0) 0 - target else target).to_u64_wrap().min(format.infinity)
		if (target < 0) magnitude.bitwise_or(format.sign_bit) else magnitude
	}

	with_exponent : HighFloat.Format, U64, Bool, I32 -> U64
	with_exponent = |format, fraction, negative, biased| {
		fraction_bits = format.precision - 1
		mask = (1.U64).shl_wrap(fraction_bits) - 1
		sign = if (negative) format.sign_bit else 0
		sign.bitwise_or(biased.to_u64_wrap().shl_wrap(fraction_bits)).bitwise_or(fraction.bitwise_and(mask))
	}

	in_range : U64, I32, I32 -> I32
	in_range = |fraction, low, high| low + (fraction.shr_zf_wrap(40) % (high - low + 1).to_u64_wrap()).to_i32_wrap()

	float : HighFloat.Format, HighFloat.Hp -> U64
	float = |format, value| HighFloat.round(format, value, Nearest)

	## The zeros and infinities, chosen by two bits.
	extreme : HighFloat.Format, I64 -> U64
	extreme = |format, choice| {
		sign = if (choice % 2 == 0) 0 else format.sign_bit
		sign.bitwise_or(if ((choice // 2) % 2 == 0) 0 else format.infinity)
	}

	## Compose the base: raw bits; a float a few ULP from one; a moderate
	## magnitude of either sign; a power of two; a small integer; or a zero
	## or infinity.
	base : HighFloat.Format, Input -> U64
	base = |format, input| {
		n = input.small.to_i64()
		one = float(format, HighFloat.one)
		match input.base_mode {
			0 => input.base_raw.bitwise_and(HighFloat.width_mask(format))
			1 => step(format, one, n)
			2 => with_exponent(format, input.base_raw, Bool.False, in_range(input.fraction, format.bias - 6, format.bias + 6))
			3 => float(format, HighFloat.power_of_two(n.to_i32_wrap()))
			4 => with_exponent(format, input.base_raw, Bool.True, in_range(input.fraction, format.bias - 6, format.bias + 6))
			5 => float(format, HighFloat.from_i64(n))
			_ => extreme(format, n)
		}
	}

	## Compose the exponent: raw bits; a small integer; a half-integer; a
	## moderate magnitude; a huge one; one that puts the result within a
	## few ULP of the overflow or underflow threshold; or a special value.
	exponent : HighFloat.Format, U64, Input -> U64
	exponent = |format, x, input| {
		n = input.small.to_i64()
		match input.exponent_mode {
			0 => input.exponent_raw.bitwise_and(HighFloat.width_mask(format))
			1 => float(format, HighFloat.from_i64(n))
			2 => float(format, HighFloat.scale(HighFloat.from_i64(2 * n + 1), -1))
			3 => with_exponent(format, input.exponent_raw, n < 0, in_range(input.fraction, format.bias - 4, format.bias + 6))
			4 => with_exponent(format, input.exponent_raw, n < 0, in_range(input.fraction, format.bias + 20, 2 * format.bias))
			5 => {
				magnitude = HighFloat.abs(HighFloat.from_bits(format, x))
				if magnitude.mant == 0 or x.bitwise_and(format.sign_bit - 1) >= format.infinity or magnitude == HighFloat.one {
					input.exponent_raw.bitwise_and(HighFloat.width_mask(format))
				} else {
					# log2|x|, and the exponent landing on 2^(bias + 1) or
					# on the least subnormal, 2^(2 - bias - precision).
					log2 = PowRef.ln2()
					binary_log = HighFloat.div(PowRef.ln(magnitude, log2), log2)
					edge = if (input.fraction % 2 == 0) format.bias + 1 else 2 - format.bias - format.precision.to_i32()
					step(format, float(format, HighFloat.div(HighFloat.from_i64(edge.to_i64()), binary_log)), n)
				}
			}
			_ => {
				one = float(format, HighFloat.one)
				half = float(format, HighFloat.scale(HighFloat.one, -1))
				choices = [0, format.sign_bit, format.infinity, format.infinity.bitwise_or(format.sign_bit), one, one.bitwise_or(format.sign_bit), half, half.bitwise_or(format.sign_bit), float(format, HighFloat.from_i64(2))]
				choices.get(input.fraction % choices.len()) ?? 0
			}
		}
	}

	## A result meets the expectation: the exact special bits, any NaN, or
	## a float of the reference's sign within one ULP of the exact power,
	## widened by `slack` ULP. An exact power the format can represent must
	## come back exactly, as a one-ULP bound implies and as fdlibm's e_pow.c
	## promises for integer powers of integers.
	meets : HighFloat.Format, I64, PowRef.Expected, U64 -> Bool
	meets = |format, slack, expectation, bits|
		match expectation {
			Bits(b) => bits == b
			NaN => HighFloat.is_nan(format, bits)
			Value(approx) => {
				range = HighFloat.allowed(format, approx)
				position = HighFloat.ordered(format, bits)
				sign_ok = (bits.bitwise_and(format.sign_bit) != 0) == approx.value.negative
				# A magnitude at or beyond 2^(emax + 1) rounds to infinity in
				# every direction, so overflow admits no slack.
				infinite = HighFloat.ordered(format, format.infinity)
				widen = if (range.low >= infinite or range.high <= 0 - infinite) 0 else slack
				!HighFloat.is_nan(format, bits) and sign_ok and position >= range.low - widen and position <= range.high + widen
			}
		}

	judge : HighFloat.Format, I64, U64, U64, PowRef.Expected, Observed, U64 -> Failure
	judge = |format, slack, x, y, e, o, allocations| {
		parity = PowRef.parity(format, y)
		mirror_ok =
			if HighFloat.is_nan(format, x) or parity == NotInteger {
				Bool.True
			} else if HighFloat.is_nan(format, o.pow) {
				HighFloat.is_nan(format, o.mirrored)
			} else {
				o.mirrored == (if (parity == Odd) o.pow.bitwise_xor(format.sign_bit) else o.pow)
			}
		if allocations != 0 {
			Allocated
		} else if !meets(format, slack, e, o.pow) {
			WrongPow
		} else if !mirror_ok {
			WrongMirror
		} else {
			Correct
		}
	}

	## `reciprocal_root_slack` is extra slack for the exponent -0.5 alone, a
	## known defect isolated in its own target.
	Width : { name : Str, format : HighFloat.Format, slack : I64, reciprocal_root_slack : I64, minus_one_defect : Bool, exact_exponent : U64 }

	## A known F64 defect, isolated in fdF64PowDefects: with a base of
	## magnitude one, the fdlibm kernel's "|y| > 2^64 must overflow" branch
	## (high word of |y| above 0x43F00000) is reached because ieee.zig drops
	## fdlibm's |x| = 1 special case, so pow(-1, y) returns inf or 0 for
	## those even integers y instead of 1. With `minus_one_defect` set, the
	## targets reject such inputs, the mirrored call included.
	known_defect : Width, U64, U64 -> Bool
	known_defect = |width, x, y| {
		format = width.format
		magnitude_one = x.bitwise_and(format.sign_bit - 1) == HighFloat.round(format, HighFloat.one, Nearest)
		y_magnitude = y.bitwise_and(format.sign_bit - 1)
		width.minus_one_defect and magnitude_one and y_magnitude < format.infinity and y_magnitude.shr_zf_wrap(32) > 0x43F00000
	}

	## The slack for one exponent.
	slack_for : Width, U64 -> I64
	slack_for = |width, y| {
		minus_half = HighFloat.round(width.format, HighFloat.negate(HighFloat.scale(HighFloat.one, -1)), Nearest)
		if (y == minus_half) width.slack + width.reciprocal_root_slack else width.slack
	}

	Case : { x : U64, y : U64 }

	mutant! : Width, Str, Case, PowRef.Expected, Observed, Failure => {}
	mutant! = |width, goal, { x, y }, e, faulty, failure| {
		if judge(width.format, slack_for(width, y), x, y, e, faulty, 0) != failure {
			crash "${width.name} ${goal} went undetected"
		}
		Star.mark!(goal)
	}

	verify! : Width, U64, U64, Observed, Star.Stats => {}
	verify! = |width, x, y, o, stats| {
		format = width.format
		e = PowRef.expected(format, x, y)
		failure = judge(format, slack_for(width, y), x, y, e, o, stats.allocs + stats.reallocs + stats.requested_bytes)
		if failure != Correct {
			crash "${width.name} pow ${Str.inspect(failure)} at bits ${Str.inspect((x, y))}: ${Str.inspect(o)}"
		}
		case = { x, y }
		f = |value| float(format, value)
		int = |n| f(HighFloat.from_i64(n))
		one = int(1)
		nan = format.infinity.bitwise_or((1.U64).shl_wrap(format.precision - 2))
		far = 2 + slack_for(width, y)
		match e {
			Value(_) => Star.mark!("computed")
			Bits(_) => Star.mark!("special")
			NaN => Star.mark!("undefined")
		}
		if x == int(2) and y == f(HighFloat.scale(HighFloat.one, -1)) {
			Star.mark!("square root of two")
			mutant!(width, "mutant:pow-two-ulp", case, e, { ..o, pow: step(format, o.pow, far) }, WrongPow)
		}
		if x == int(-8) and y == f(HighFloat.div_int(HighFloat.one, 3)) {
			Star.mark!("negative base, fractional exponent")
			mutant!(width, "mutant:pow-real-cube-root", case, e, { ..o, pow: int(-2) }, WrongPow)
		}
		if HighFloat.is_nan(format, x) and y == 0 {
			Star.mark!("NaN to the zero")
			mutant!(width, "mutant:pow-nan-propagates", case, e, { ..o, pow: nan }, WrongPow)
		}
		if x == one and HighFloat.is_nan(format, y) {
			Star.mark!("one to the NaN")
			mutant!(width, "mutant:pow-one-nan", case, e, { ..o, pow: nan }, WrongPow)
		}
		if x == one.bitwise_or(format.sign_bit) and y == format.infinity {
			Star.mark!("minus one to infinity")
			mutant!(width, "mutant:pow-minus-one-infinity", case, e, { ..o, pow: nan }, WrongPow)
		}
		if x == format.sign_bit and y == int(-3) {
			Star.mark!("negative zero, negative odd")
			mutant!(width, "mutant:pow-zero-pole-sign", case, e, { ..o, pow: format.infinity }, WrongPow)
		}
		if x == format.sign_bit and y == int(-2) {
			Star.mark!("negative zero, negative even")
			mutant!(width, "mutant:pow-zero-even-pole-sign", case, e, { ..o, pow: format.infinity.bitwise_or(format.sign_bit) }, WrongPow)
		}
		if x == int(-2) and y == int(3) {
			Star.mark!("negative base, odd exponent")
			mutant!(width, "mutant:pow-drops-sign", case, e, { ..o, pow: int(8) }, WrongPow)
			mutant!(width, "mutant:pow-mirror-even", case, e, { ..o, mirrored: o.pow }, WrongMirror)
		}
		if x == int(10) and y == width.exact_exponent {
			Star.mark!("exact power")
			mutant!(width, "mutant:pow-inexact", case, e, { ..o, pow: step(format, o.pow, 1 + slack_for(width, y)) }, WrongPow)
		}
		if x == int(2) and o.pow == 1 {
			Star.mark!("least subnormal")
		}
		# 2^8 times the least subnormal, far more steps from zero than any
		# slack.
		if x == int(2) and o.pow == 256 {
			Star.mark!("subnormal power")
			mutant!(width, "mutant:pow-flushes", case, e, { ..o, pow: 0 }, WrongPow)
		}
		if x == int(2) and y == int(format.bias.to_i64() + 1) {
			Star.mark!("overflow")
			mutant!(width, "mutant:pow-saturates", case, e, { ..o, pow: step(format, format.infinity, -1) }, WrongPow)
		}
		if x == format.infinity.bitwise_or(format.sign_bit) and y == int(-3) {
			Star.mark!("negative infinity, negative odd")
			mutant!(width, "mutant:pow-infinity-zero-sign", case, e, { ..o, pow: 0 }, WrongPow)
		}
		half = f(HighFloat.scale(HighFloat.one, -1))
		if x == format.sign_bit and y == half {
			Star.mark!("negative zero to the half")
			mutant!(width, "mutant:pow-half-as-sqrt", case, e, { ..o, pow: format.sign_bit }, WrongPow)
		}
		if x == format.infinity.bitwise_or(format.sign_bit) and y == half {
			Star.mark!("negative infinity to the half")
			mutant!(width, "mutant:pow-half-of-negative-infinity", case, e, { ..o, pow: nan }, WrongPow)
		}
		mutant!(width, "mutant:allocates", case, e, o, Correct)
		if judge(format, slack_for(width, y), x, y, e, o, 1) != Allocated {
			crash "an allocation went undetected"
		}
	}

	goals : List(Str)
	goals = [
		"pow",
		"computed",
		"special",
		"undefined",
		"square root of two",
		"negative base, fractional exponent",
		"NaN to the zero",
		"one to the NaN",
		"minus one to infinity",
		"negative zero, negative odd",
		"negative zero, negative even",
		"negative base, odd exponent",
		"exact power",
		"least subnormal",
		"subnormal power",
		"overflow",
		"negative infinity, negative odd",
		"negative zero to the half",
		"negative infinity to the half",
		"mutant:pow-two-ulp",
		"mutant:pow-real-cube-root",
		"mutant:pow-nan-propagates",
		"mutant:pow-one-nan",
		"mutant:pow-minus-one-infinity",
		"mutant:pow-zero-pole-sign",
		"mutant:pow-zero-even-pole-sign",
		"mutant:pow-drops-sign",
		"mutant:pow-mirror-even",
		"mutant:pow-inexact",
		"mutant:pow-flushes",
		"mutant:pow-saturates",
		"mutant:pow-infinity-zero-sign",
		"mutant:pow-half-as-sqrt",
		"mutant:pow-half-of-negative-infinity",
		"mutant:allocates",
	]
}
