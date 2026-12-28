app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import OraclePolicy

Input := { hi : U64, lo : U64, mode : U8, fraction : U64 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			hi: Fuzz.u64,
			lo: Fuzz.u64,
			mode: Fuzz.u8_in(0, 7),
			fraction: Fuzz.u64,
		}.Fuzz
	}
}

one : I128
one = 1_000_000_000_000_000_000

half : I128
half = 500_000_000_000_000_000

## Biased toward whole numbers, exact halves, values one atto either side of
## a half, and the extremes where rounding overflows.
pick_value : Input -> I128
pick_value = |input| {
	raw = I128.bitwise_or(I128.shl_wrap(U64.to_i128(input.hi), 64), U64.to_i128(input.lo))
	whole = I128.times_wrap(I128.div_trunc_by(raw, one), one)
	sign = if (raw < 0) -1 else 1
	match input.mode {
		0 => Dec.to_attos(Dec.lowest)
		1 => Dec.to_attos(Dec.highest)
		2 => whole
		3 => I128.plus_wrap(whole, sign * half)
		4 => I128.plus_wrap(whole, sign * (half - 1))
		5 => I128.plus_wrap(whole, sign * (half + 1))
		6 => I128.plus_wrap(whole, sign * (U64.to_i128(input.fraction) % one))
		_ => raw
	}
}

to_dec_try : Try(I128, _) -> Try(Dec, [Overflow])
to_dec_try = |attos|
	match attos {
		Ok(value) => Ok(Dec.from_attos(value))
		Err(_) => Err(Overflow)
	}

## Independent references, built on the Euclidean remainder (`mod_by`) and
## checked `I128` arithmetic rather than the builtins' division helpers.
floor_ref : I128 -> Try(Dec, [Overflow])
floor_ref = |x| to_dec_try(I128.minus_try(x, I128.mod_by(x, one)))

ceiling_ref : I128 -> Try(Dec, [Overflow])
ceiling_ref = |x| {
	below = I128.mod_by(x, one)
	if (below == 0) Ok(Dec.from_attos(x)) else to_dec_try(I128.plus_try(x, one - below))
}

round_ref : I128 -> Try(Dec, [Overflow])
round_ref = |x| {
	below = I128.mod_by(x, one)
	if below < half {
		floor_ref(x)
	} else if below > half {
		ceiling_ref(x)
	} else if x >= 0 {
		ceiling_ref(x)
	} else {
		floor_ref(x)
	}
}

Observation : { rounded : Try(Dec, [Overflow]), floored : Try(Dec, [Overflow]), ceiled : Try(Dec, [Overflow]), truncated : Dec }

check : I128, Observation -> [Correct, WrongRound, WrongFloor, WrongCeiling, WrongTrunc]
check = |attos, observed| {
	if observed.rounded != round_ref(attos) {
		WrongRound
	} else if observed.floored != floor_ref(attos) {
		WrongFloor
	} else if observed.ceiled != ceiling_ref(attos) {
		WrongCeiling
	} else if observed.truncated.to_attos() != attos - I128.rem_by(attos, one) {
		WrongTrunc
	} else {
		Correct
	}
}

## The largest magnitude whose fraction rounds down but exceeds the
## headroom left above it.
near_highest : Dec
near_highest = 170141183460469231731.4

sample : Dec -> Input
sample = |x| {
	raw = x.to_attos()
	Input.{ hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap(), mode: 7, fraction: 0 }
}

## The whole-number rounding functions must match their references, agree
## with their `_try` forms and with `Dec.round_to`, bracket the input, mirror
## each other under negation, fix whole numbers, and never allocate.
test! : Input => Fuzz.Outcome
test! = |input| {
	if input.mode > 7 {
		return Fuzz.reject
	}
	x_attos = pick_value(input)
	x = Dec.from_attos(x_attos)

	# Scalar arithmetic has no heap storage, so both allocations and bytes are zero.
	{ value: observed, stats } = Star.measure!(
		"round",
		|| {
			rounded: Dec.round_try(x),
			floored: Dec.floor_try(x),
			ceiled: Dec.ceiling_try(x),
			truncated: Dec.trunc(x),
		},
	)
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "unexpected allocation in Dec rounding"
	}

	{ rounded, floored, ceiled, truncated } = observed
	verdict = check(x_attos, observed)
	if verdict != Correct {
		crash "Dec whole rounding ${Str.inspect(verdict)} for ${Str.inspect(x)}: ${Str.inspect(observed)}"
	}

	# These exact answers also pin the integer model. Check each injected
	# fault against the passing observation before reporting its goal.
	if x == -2.5 {
		if rounded != Ok(-3) or floored != Ok(-3) or ceiled != Ok(-2) or truncated != -2 {
			crash "incorrect rounding of -2.5"
		}
		Star.mark!("negative half")
		if check(x_attos, { ..observed, rounded: Ok(-2) }) != WrongRound {
			crash "accepted a negative tie rounded to even"
		}
		Star.mark!("mutant:tie-to-even")
		if check(x_attos, { ..observed, floored: Ok(truncated) }) != WrongFloor {
			crash "accepted truncation as floor"
		}
		Star.mark!("mutant:floor-as-trunc")
		if check(x_attos, { ..observed, truncated: -3 }) != WrongTrunc {
			crash "accepted floor as truncation"
		}
		Star.mark!("mutant:trunc-as-floor")
	}
	if x == 2.5 and rounded == Ok(3) {
		Star.mark!("positive half")
		if check(x_attos, { ..observed, ceiled: Ok(truncated) }) != WrongCeiling {
			crash "accepted truncation as ceiling"
		}
		Star.mark!("mutant:ceiling-as-trunc")
	}
	if x_attos == half - 1 and rounded == Ok(0) {
		Star.mark!("below half")
	}
	if x_attos == half + 1 and rounded == Ok(1) {
		Star.mark!("above half")
	}
	if x == 0 and rounded == Ok(0) {
		Star.mark!("whole zero")
	}
	if x == Dec.highest and rounded == Err(Overflow) and ceiled == Err(Overflow) {
		Star.mark!("positive overflow")
		if check(x_attos, { ..observed, rounded: Ok(Dec.highest) }) != WrongRound {
			crash "accepted saturation on overflow"
		}
		Star.mark!("mutant:saturating-round")
	}
	if x == Dec.lowest and rounded == Err(Overflow) and floored == Err(Overflow) {
		Star.mark!("negative overflow")
	}
	# Adding a half before truncating overflows here although the
	# rounded value fits.
	if x == near_highest and rounded == Ok(170141183460469231731) and ceiled == Err(Overflow) {
		Star.mark!("near highest")
		if check(x_attos, { ..observed, rounded: Err(Overflow) }) != WrongRound {
			crash "accepted overflow before rounding"
		}
		Star.mark!("mutant:overflow-before-rounding")
	}
	if x == -near_highest and rounded == Ok(-170141183460469231731) and floored == Err(Overflow) {
		Star.mark!("near lowest")
	}
	if x == 3 and ceiled == Ok(3) {
		Star.mark!("positive whole")
		if check(x_attos, { ..observed, ceiled: Ok(4) }) != WrongCeiling {
			crash "accepted a ceiling that moved a whole number"
		}
		Star.mark!("mutant:ceiling-moves-whole")
	}
	if x == -3 and floored == Ok(-3) {
		Star.mark!("negative whole")
	}

	if rounded != Dec.round_to_try(x, { step: 1.0, ties: AwayFromZero }) {
		crash "Dec.round_try disagreed with Dec.round_to_try at step 1"
	}

	match rounded {
		Ok(r) => if Dec.round(x) != r {
			crash "Dec.round disagreed with Dec.round_try"
		}
		Err(_) => {}
	}
	match floored {
		Ok(f) => {
			if Dec.floor(x) != f {
				crash "Dec.floor disagreed with Dec.floor_try"
			}
			if f > x {
				crash "Dec.floor returned a value above its input"
			}
			if Dec.floor_try(f) != Ok(f) {
				crash "Dec.floor did not fix a whole number"
			}
		}
		Err(_) => {}
	}
	match ceiled {
		Ok(c) => {
			if Dec.ceiling(x) != c {
				crash "Dec.ceiling disagreed with Dec.ceiling_try"
			}
			if c < x {
				crash "Dec.ceiling returned a value below its input"
			}
			if Dec.ceiling_try(c) != Ok(c) {
				crash "Dec.ceiling did not fix a whole number"
			}
		}
		Err(_) => {}
	}

	match (floored, ceiled) {
		(Ok(f), Ok(c)) => if !(c == f or c == f + 1.0) {
			crash "Dec.ceiling and Dec.floor were not adjacent whole numbers"
		}
		_ => {}
	}

	if x >= 0.0 and Ok(truncated) != floored {
		crash "Dec.trunc of a non-negative value differed from Dec.floor"
	}
	if x < 0.0 and Ok(truncated) != ceiled {
		crash "Dec.trunc of a negative value differed from Dec.ceiling"
	}

	if x != Dec.lowest {
		negated = Dec.negate(x)
		match floored {
			Ok(f) if f != Dec.lowest => if Dec.ceiling_try(negated) != Ok(Dec.negate(f)) {
				crash "Dec.floor(x) was not -Dec.ceiling(-x)"
			}
			_ => {}
		}
		match rounded {
			Ok(r) if r != Dec.lowest => if Dec.round_try(negated) != Ok(Dec.negate(r)) {
				crash "Dec.round was not symmetric under negation"
			}
			_ => {}
		}
	}

	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "zero", revision: "1", make: || sample(0) }),
		Fuzz.example({ name: "negative-half", revision: "1", make: || sample(-2.5) }),
		Fuzz.example({ name: "positive-half", revision: "1", make: || sample(2.5) }),
		Fuzz.example({ name: "below-half", revision: "1", make: || sample(0.499999999999999999) }),
		Fuzz.example({ name: "above-half", revision: "1", make: || sample(0.500000000000000001) }),
		Fuzz.example({ name: "lowest", revision: "1", make: || sample(Dec.lowest) }),
		Fuzz.example({ name: "highest", revision: "1", make: || sample(Dec.highest) }),
		Fuzz.example({ name: "near-highest", revision: "1", make: || sample(near_highest) }),
		Fuzz.example({ name: "near-lowest", revision: "1", make: || sample(-near_highest) }),
		Fuzz.example({ name: "positive-whole", revision: "1", make: || sample(3) }),
		Fuzz.example({ name: "negative-whole", revision: "1", make: || sample(-3) }),
	],
	name: "decRound",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: Str.inspect,
}).with_goals([
	"whole zero",
	"negative half",
	"positive half",
	"below half",
	"above half",
	"negative overflow",
	"positive overflow",
	"mutant:tie-to-even",
	"mutant:floor-as-trunc",
	"mutant:trunc-as-floor",
	"mutant:ceiling-as-trunc",
	"mutant:saturating-round",
	"near highest",
	"near lowest",
	"positive whole",
	"negative whole",
	"mutant:overflow-before-rounding",
	"mutant:ceiling-moves-whole",
])
