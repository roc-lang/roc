app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import OraclePolicy

Input := { hi : U64, lo : U64, value_mode : U8, offset_mode : U8, step_raw : U64, step_exp : U8, step_mode : U8, even : Bool }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			hi: Fuzz.u64,
			lo: Fuzz.u64,
			value_mode: Fuzz.u8_in(0, 4),
			offset_mode: Fuzz.u8_in(0, 6),
			step_raw: Fuzz.u64,
			step_exp: Fuzz.u8_in(0, 38),
			step_mode: Fuzz.u8_in(0, 5),
			even: Fuzz.map(Fuzz.u8_in(0, 1), |bit| bit == 1),
		}.Fuzz
	}
}

pow10 : U8 -> I128
pow10 = |exponent| if (exponent == 0) 1 else 10 * pow10(exponent - 1)

attos_from : U64, U64 -> I128
attos_from = |hi, lo| I128.bitwise_or(I128.shl_wrap(U64.to_i128(hi), 64), U64.to_i128(lo))

positive : I128 -> I128
positive = |attos|
	if attos > 0 {
		attos
	} else if attos == 0 {
		1
	} else if attos == I128.lowest {
		I128.highest
	} else {
		0 - attos
	}

## Always positive: a non-positive step crashes by design, and every crash is
## a finding.
pick_step : Input -> I128
pick_step = |input| {
	raw = U64.to_i128(input.step_raw)
	match input.step_mode {
		0 => 1
		1 => pow10(input.step_exp)
		2 => pow10(input.step_exp % 19) * (raw % 20 + 1)
		3 => raw + 1
		4 => positive(attos_from(input.step_raw, input.lo))
		_ => Dec.to_attos(Dec.highest)
	}
}

## Most values sit on or next to a multiple of the step, so ties and the
## halfway boundary get hit constantly.
pick_value : Input, I128 -> I128
pick_value = |input, step| {
	base = match input.value_mode {
		0 => Dec.to_attos(Dec.lowest)
		1 => Dec.to_attos(Dec.highest)
		2 => U64.to_i128(input.lo)
		3 => 0 - U64.to_i128(input.lo)
		_ => attos_from(input.hi, input.lo)
	}
	multiple = I128.times_wrap(I128.div_trunc_by(base, step), step)
	half = I128.div_trunc_by(step, 2)
	match input.offset_mode {
		0 => base
		1 => multiple
		2 => I128.plus_wrap(multiple, half)
		3 => I128.minus_wrap(multiple, half)
		4 => I128.plus_wrap(I128.plus_wrap(multiple, half), 1)
		5 => I128.minus_wrap(I128.plus_wrap(multiple, half), 1)
		_ => I128.plus_wrap(multiple, U64.to_i128(input.hi % 1000))
	}
}

## Independent reference, built on floored division and the Euclidean
## remainder instead of the builtin's truncated division.
reference : I128, I128, [AwayFromZero, ToEven] -> Try(Dec, [Overflow])
reference = |x, step, ties| {
	lower = I128.div_floor_by(x, step)
	below = I128.mod_by(x, step)
	above = step - below
	quotient = if below == 0 {
		lower
	} else if below < above {
		lower
	} else if below > above {
		lower + 1
	} else {
		match ties {
			AwayFromZero => if (x >= 0) lower + 1 else lower
			ToEven => if (I128.is_even(lower)) lower else lower + 1
		}
	}
	match I128.times_try(quotient, step) {
		Ok(attos) => Ok(Dec.from_attos(attos))
		Err(_) => Err(Overflow)
	}
}

check : I128, I128, [AwayFromZero, ToEven], Try(Dec, [Overflow]) -> [Correct, WrongMultiple, MissedOverflow, UnexpectedOverflow]
check = |x, step, ties, actual|
	match (reference(x, step, ties), actual) {
		(Ok(expected), Ok(value)) => if (value == expected) Correct else WrongMultiple
		(Ok(_), Err(_)) => UnexpectedOverflow
		(Err(_), Ok(_)) => MissedOverflow
		(Err(_), Err(_)) => Correct
	}

# Use the direct-value mode and a power of ten in attos.
sample : Dec, U8, Bool -> Input
sample = |x, exponent, even| {
	raw = x.to_attos()
	Input.{ hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap(), value_mode: 4, offset_mode: 0, step_raw: 0, step_exp: exponent, step_mode: 1, even }
}

## `Dec.round_to_try` must match the reference, and `Dec.round_to` must agree
## with it. On success the result is a multiple of the step no more than half
## a step away, `ToEven` ties land on even multiples, rounding is idempotent
## and odd-symmetric, and nothing allocates.
test! : Input => Fuzz.Outcome
test! = |input| {
	if input.step_exp > 38 or input.step_mode > 5 or input.offset_mode > 6 or input.value_mode > 4 {
		return Fuzz.reject
	}

	step_attos = pick_step(input)
	x_attos = pick_value(input, step_attos)
	x = Dec.from_attos(x_attos)
	step = Dec.from_attos(step_attos)
	ties = if (input.even) ToEven else AwayFromZero
	options = { step, ties }

	# Fixed-width scalar result. No heap storage is needed, even on overflow.
	{ value: result, stats } = Star.measure!("round_to", || Dec.round_to_try(x, options))
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "unexpected allocation in Dec.round_to_try"
	}

	verdict = check(x_attos, step_attos, ties, result)
	if verdict != Correct {
		crash "Dec.round_to_try ${Str.inspect(verdict)} for ${Str.inspect({ x, options })}: ${Str.inspect(result)}"
	}

	if x == 2.345 and step == 0.01 {
		if input.even and result == Ok(2.34) {
			Star.mark!("even lower")
			if check(x_attos, step_attos, ties, Ok(2.35)) != WrongMultiple {
				crash "accepted ties away under ToEven"
			}
			Star.mark!("mutant:always-away")
		}
		if !input.even and result == Ok(2.35) {
			Star.mark!("away positive")
			if check(x_attos, step_attos, ties, Ok(2.34)) != WrongMultiple {
				crash "accepted ties to even under AwayFromZero"
			}
			Star.mark!("mutant:always-even")
		}
	}
	if x == 2.355 and step == 0.01 and input.even and result == Ok(2.36) {
		Star.mark!("even upper")
	}
	if x == -2.345 and step == 0.01 and !input.even and result == Ok(-2.35) {
		Star.mark!("away negative")
		if check(x_attos, step_attos, ties, Ok(-2.34)) != WrongMultiple {
			crash "accepted negative tie towards positive infinity"
		}
		Star.mark!("mutant:ties-up")
	}
	if step == 0.01 and x == 2.344999999999999999 and result == Ok(2.34) {
		Star.mark!("below tie")
	}
	if step == 0.01 and x == 2.345000000000000001 and result == Ok(2.35) {
		Star.mark!("above tie")
	}
	# An odd number of attos has no representable tie. Truncating
	# step/2 and treating that integer as a tie would round 1 up to 3.
	if x_attos == 1 and step_attos == 3 and !input.even and result == Ok(0) {
		Star.mark!("odd step")
		if check(x_attos, step_attos, ties, Ok(step)) != WrongMultiple {
			crash "accepted a false tie on an odd step"
		}
		Star.mark!("mutant:truncate-half")
	}
	if x == Dec.lowest and step_attos == 1 and result == Ok(x) {
		Star.mark!("minimum step")
		if check(x_attos, step_attos, ties, Err(Overflow)) != UnexpectedOverflow {
			crash "accepted overflow on an exact multiple"
		}
		Star.mark!("mutant:spurious-overflow")
	}
	# A value below one step can still round away from zero.
	if x == 0.7 and step == 1 and result == Ok(1) {
		Star.mark!("within one step")
		if check(x_attos, step_attos, ties, Ok(0)) != WrongMultiple {
			crash "accepted a value within one step collapsing to zero"
		}
		Star.mark!("mutant:collapse-to-zero")
	}
	if x == Dec.highest and step == 1000 and result == Err(Overflow) {
		Star.mark!("overflow")
		if check(x_attos, step_attos, ties, Ok(Dec.highest)) != MissedOverflow {
			crash "accepted saturation on overflow"
		}
		Star.mark!("mutant:saturate")
	}

	match result {
		Err(Overflow) => Fuzz.keep
		Ok(rounded) => {
			if Dec.round_to(x, options) != rounded {
				crash "Dec.round_to disagreed with Dec.round_to_try"
			}

			rounded_attos = Dec.to_attos(rounded)
			if I128.mod_by(rounded_attos, step_attos) != 0 {
				crash "Dec.round_to returned a value that is not a multiple of step"
			}

			distance = match I128.minus_try(rounded_attos, x_attos) {
				Ok(d) => I128.abs(d)
				Err(_) => {
					crash "Dec.round_to moved further than any step"
				}
			}
			if distance > step_attos - distance {
				crash "Dec.round_to moved more than half a step"
			}

			if input.even and distance == step_attos - distance and I128.is_odd(I128.div_trunc_by(rounded_attos, step_attos)) {
				crash "Dec.round_to with ToEven rounded a tie to an odd multiple"
			}

			if Dec.round_to(rounded, options) != rounded {
				crash "Dec.round_to was not idempotent"
			}

			if x != Dec.lowest and rounded != Dec.lowest {
				mirrored = Dec.round_to_try(Dec.negate(x), options)
				if mirrored != Ok(Dec.negate(rounded)) {
					crash "Dec.round_to was not symmetric under negation"
				}
			}

			Fuzz.keep
		}
	}
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "even-lower", revision: "1", make: || sample(2.345, 16, True) }),
		Fuzz.example({ name: "even-upper", revision: "1", make: || sample(2.355, 16, True) }),
		Fuzz.example({ name: "positive-away", revision: "1", make: || sample(2.345, 16, False) }),
		Fuzz.example({ name: "negative-away", revision: "1", make: || sample(-2.345, 16, False) }),
		Fuzz.example({ name: "below-tie", revision: "1", make: || sample(2.344999999999999999, 16, False) }),
		Fuzz.example({ name: "above-tie", revision: "1", make: || sample(2.345000000000000001, 16, True) }),
		Fuzz.example({ name: "odd-step", revision: "1", make: || Input.{ hi: 0, lo: 1, value_mode: 2, offset_mode: 0, step_raw: 2, step_exp: 0, step_mode: 3, even: False } }),
		Fuzz.example({ name: "minimum-step", revision: "1", make: || sample(Dec.lowest, 0, True) }),
		Fuzz.example({ name: "overflow", revision: "1", make: || sample(Dec.highest, 21, True) }),
		Fuzz.example({ name: "within-one-step", revision: "1", make: || sample(0.7, 18, False) }),
	],
	name: "decRoundTo",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: Str.inspect,
}).with_goals([
	"even lower",
	"even upper",
	"away positive",
	"away negative",
	"below tie",
	"above tie",
	"odd step",
	"minimum step",
	"overflow",
	"mutant:truncate-half",
	"mutant:always-away",
	"mutant:always-even",
	"mutant:ties-up",
	"mutant:saturate",
	"mutant:spurious-overflow",
	"within one step",
	"mutant:collapse-to-zero",
])
