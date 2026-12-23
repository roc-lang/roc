app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecFixed
import DecModel
import Limb
import OraclePolicy

## A base and an exponent, each a composed piece with a shape: short
## decimals and whole numbers make exact powers common, bases next to one
## make large exponents meaningful, and fractional exponents take the
## exp(y ln x) path.
Input := { base : DecModel.Piece, base_shape : U8, exponent : DecModel.Piece, exponent_shape : U8, nudge : I8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			base: DecModel.piece,
			base_shape: Fuzz.u8_in(0, 3),
			exponent: DecModel.piece,
			exponent_shape: Fuzz.u8_in(0, 4),
			nudge: Fuzz.i8,
		}.Fuzz
	}
}

one : I128
one = DecModel.scale_i

whole : I128 -> Bool
whole = |x| I128.rem_by(x, one) == 0

exponent_of : Input -> I128
exponent_of = |{ exponent, exponent_shape, .. }| {
	free = DecModel.attos(exponent)
	match exponent_shape {
		0 => exponent.lo.to_i8_wrap().to_i128() * one
		1 => (exponent.lo % 9).to_i128() * one
		2 => ((exponent.lo % 20_001).to_i128() - 10_000) * 100_000_000_000_000
		3 => exponent.lo.to_i8_wrap().to_i128() * (one // 2)
		_ => free
	}
}

## A fractional exponent needs a positive base, so derive one from the
## generated base rather than rejecting the input.
base_of : Input -> I128
base_of = |input| {
	{ base, base_shape, nudge, .. } = input
	free = DecModel.attos(base)
	raw = match base_shape {
		0 => free
		1 => ((base.lo % 200_001).to_i128() - 100_000) * 10_000_000_000_000_000
		2 => one + nudge.to_i128() * DecModel.pow10(base.lo % 12)
		_ => base.lo.to_i8_wrap().to_i128() * one
	}
	if whole(exponent_of(input)) or raw > 0 {
		raw
	} else if raw == 0 or raw == I128.lowest {
		one
	} else {
		0 - raw
	}
}

pow10u : U128 -> U128
pow10u = |n| if (n == 0) 1 else 10 * pow10u(n - 1)

## The number of fractional decimal digits of a count of attos.
digits : U128 -> U128
digits = |m| {
	var $rest = m
	var $zeros = 0.U128
	while $zeros < 18 and $rest != 0 and $rest % 10 == 0 {
		$rest = $rest // 10
		$zeros = $zeros + 1
	}
	if (m == 0) 0 else 18 - $zeros
}

## b^n * 10^-(d n) is exact in attos when d n <= 18: each partial power
## has at most d n fractional digits, so no truncating multiply loses one.
exact_power : I128, U128 -> Try(Try(I128, [Overflow]), [Inexact])
exact_power = |base, n| {
	m = Limb.magnitude(base)
	d = digits(m)
	negative = base < 0 and n % 2 == 1
	if d > 0 and n > 18 / d {
		Err(Inexact)
	} else if n == 0 {
		Ok(Ok(one))
	} else {
		b = m // pow10u(18 - d)
		if b <= 1 {
			Ok(Ok(if (negative) 0 - b.to_i128_wrap() * pow10u(18 - d * n).to_i128_wrap() else b.to_i128_wrap() * pow10u(18 - d * n).to_i128_wrap()))
		} else {
			var $acc = Limb.from(1)
			var $k = 0.U128
			while $k < n and $acc.hi == 0 {
				$acc = Limb.mul($acc.lo, b)
				$k = $k + 1
			}
			if $acc.hi != 0 {
				Ok(Err(Overflow))
			} else {
				Ok(Limb.signed(negative, Limb.mul($acc.lo, pow10u(18 - d * n))))
			}
		}
	}
}

## What the contract and the model say `Dec.pow` must return. `Crash`
## covers inputs the contract says crash, or that the model cannot rule out
## crashing (a power that overflows mid-way, a reciprocal of a power that
## may truncate to zero).
Expectation : [Exact(I128), Near(I128, U128), Crash]

saturated : Limb.Wide -> U128
saturated = |w| if (w.hi != 0) U128.highest else w.lo

## First-order bound on the truncation error of an integer power computed
## by multiplying to 18 places: at most 2 * bits(n) multiplications, each
## losing under one atto. A loss d in a partial power v = x^m changes the
## result r by about d * (n / m) * |r / v|, which is at most d * n * max(|r|, 1)
## because |r / v| <= max(|r|, 1) for every partial power.
power_tolerance : U128, U128 -> U128
power_tolerance = |n, result| {
	length = (128 - n.count_leading_zero_bits()).to_u128()
	factor = if (n >= 0x0000_0001_0000_0000_0000_0000_0000_0000) U128.highest else 2 * length * n
	scaled = saturated(Limb.div(Limb.mul(factor, U128.max(result, DecModel.scale)), DecModel.scale).quotient)
	if (scaled > U128.highest - 2) U128.highest else scaled + 2
}

signed : Bool, U128 -> I128
signed = |negative, m| if (negative) 0 - m.to_i128_wrap() else m.to_i128_wrap()

expectation : I128, I128 -> Expectation
expectation = |x, y|
	if whole(y) {
		n = I128.div_trunc_by(y, one)
		count = Limb.magnitude(n)
		negative = x < 0 and count % 2 == 1
		if x == 0 {
			if n > 0 {
				Exact(0)
			} else if n == 0 {
				Exact(one)
			} else {
				Crash
			}
		} else if n >= 0 {
			match exact_power(x, count) {
				Ok(Ok(v)) => Exact(v)
				Ok(Err(Overflow)) => Crash
				Err(Inexact) =>
					match DecFixed.float_attos(DecFixed.float_pow(DecFixed.float_of_attos(Limb.magnitude(x)), count)) {
						Ok(p) if p <= 0x7FFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF => Near(signed(negative, p), power_tolerance(count, p))
						_ => Crash
					}
			}
		} else {
			match exact_power(x, count) {
				# The power is exact, so the reciprocal truncates exactly once.
				Ok(Ok(p)) => {
					reciprocal = Limb.div(Limb.mul(DecModel.scale, DecModel.scale), Limb.magnitude(p)).quotient
					match Limb.signed(p < 0, reciprocal) {
						Ok(v) => Exact(v)
						Err(Overflow) => Crash
					}
				}
				Ok(Err(Overflow)) => Crash
				Err(Inexact) => {
					power = DecFixed.float_pow(DecFixed.float_of_attos(Limb.magnitude(x)), count)
					match (DecFixed.float_attos(power), DecFixed.float_attos(DecFixed.float_recip(power))) {
						(Ok(p), Ok(r)) if p >= 1_000_000_000 and p <= 0x7FFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF => {
							e = power_tolerance(count, p)
							# 1 / (p + e) differs from 1 / p by at most 2 e / p^2 while
							# e <= p / 2, plus one atto for the final truncation.
							if e > p // 2 {
								Crash
							} else {
								spread = saturated(Limb.div(Limb.div(Limb.mul(e, 2 * DecModel.scale * DecModel.scale), p).quotient, p).quotient)
								Near(signed(negative, r), if (spread > U128.highest - 2) U128.highest else spread + 2)
							}
						}
						_ => Crash
					}
				}
			}
		}
	} else if x == one {
		# ln 1 is exactly zero, so 1 to any power is exactly one.
		Exact(one)
	} else {
		ln_x = DecFixed.ln(x)
		product = Limb.div(Limb.mul(Limb.magnitude(y), Limb.magnitude(ln_x)), DecModel.scale).quotient
		ln_err = Limb.div(Limb.mul(Limb.magnitude(y), DecFixed.from_attos(150_000).to_u128_wrap()), DecModel.scale).quotient
		shrinking = (y < 0) != (ln_x < 0)
		if product.hi != 0 or product.lo >= 0x4000_0000_0000_0000_0000_0000_0000_0000 {
			# |y ln x| >= 64: e^-64 is below one atto. Only claim Near(0, ...)
			# when |y ln x| still exceeds 64 after subtracting |y| * epsilon_ln,
			# otherwise the ln error envelope reaches e^0 = 1 or overflow.
			threshold = Limb.add(ln_err, Limb.from(0x4000_0000_0000_0000_0000_0000_0000_0000))
			if (shrinking and product.hi < 0x0100_0000_0000_0000 and Limb.lte(threshold, product)) Near(0, 150_000) else Crash
		} else if ln_err.hi != 0 or ln_err.lo >= 0x4000_0000_0000_0000_0000_0000_0000_0000 {
			Crash
		} else {
			l = signed(shrinking, product.lo)
			err_fixed = ln_err.lo.to_i128_wrap()
			match (DecFixed.exp_attos(l), DecFixed.exp_attos(l - err_fixed), DecFixed.exp_attos(l + err_fixed)) {
				(Ok(v), Ok(v_lo), Ok(v_hi)) => {
					# Propagate the 1.5e-13 ln envelope nonlinearly via [exp(l - err), exp(l + err)],
					# plus 1.5e-13 and 150_000 attos for exp/pow itself.
					ln_spread = (v_hi - v).max(v - v_lo)
					pow_rel = saturated(Limb.div(Limb.mul(v_hi, 15), 100_000_000_000_000).quotient)
					tolerance = (150_000.U128).plus_saturated(ln_spread).plus_saturated(pow_rel)
					if (tolerance > 0x7FFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF - v) Crash else Near(v.to_i128_wrap(), tolerance)
				}
				_ => Crash
			}
		}
	}

Failure : [Correct, WrongPow, Allocated]

judge : Expectation, Try(Dec, [Skipped]), U64 -> Failure
judge = |expected, actual, allocations|
	if allocations != 0 {
		Allocated
	} else {
		ok = match (expected, actual) {
			(Exact(v), Ok(d)) => Dec.to_attos(d) == v
			(Near(v, tolerance), Ok(d)) => {
				a = Dec.to_attos(d)
				diff = if (a >= v) Limb.magnitude(a.minus_wrap(v)) else Limb.magnitude(v.minus_wrap(a))
				diff <= tolerance and a.minus_wrap(v) != I128.lowest
			}
			(Crash, Err(Skipped)) => Bool.True
			_ => Bool.False
		}
		if (ok) Correct else WrongPow
	}

mutant! : Str, Expectation, Try(Dec, [Skipped]) => {}
mutant! = |goal, expected, faulty| {
	if judge(expected, faulty, 0) != WrongPow {
		crash "${goal} went undetected"
	}
	Star.mark!(goal)
}

witness! : Dec, Dec, Expectation, Try(Dec, [Skipped]) => {}
witness! = |x, y, expected, actual| {
	if x == 1.1 and y == 2 {
		Star.mark!("exact square")
		# 1.1 * 1.1 in binary64 is 1.2100000000000002.
		mutant!("mutant:pow-through-f64", expected, Ok(1.2100000000000002))
	}
	if x == 2 and y == -1 {
		Star.mark!("negative exponent")
		mutant!("mutant:negative-exponent-ignored", expected, Ok(2))
	}
	if x == 3 and y == -1 {
		Star.mark!("repeating reciprocal")
		mutant!("mutant:reciprocal-rounds", expected, Ok(0.333333333333333334))
	}
	if x == -2 and y == 3 {
		Star.mark!("negative base")
		mutant!("mutant:pow-drops-sign", expected, Ok(8))
	}
	if x == 0 and y == 0 {
		Star.mark!("zero to the zero")
		mutant!("mutant:zero-to-the-zero", expected, Ok(0))
	}
	if x == 4 and y == 0.5 {
		Star.mark!("square root")
		mutant!("mutant:fraction-truncated", expected, Ok(1))
	}
	if x == 2 and y == 1.5 {
		Star.mark!("fractional exponent")
		mutant!("mutant:fraction-rounded", expected, Ok(4))
		mutant!("mutant:fraction-low-precision", expected, Ok(2.828427124756190097))
	}
	if x == 10 and y == 20 {
		Star.mark!("large exact power")
		mutant!("mutant:pow-off-by-atto", expected, Ok(100_000_000_000_000_000_000 - Dec.from_attos(1)))
	}
	if x == 1 and y == 0.3 {
		Star.mark!("one to a fraction")
		mutant!("mutant:one-to-fraction", expected, Ok(0.999999999999999999))
	}
	if x == 1.000001 and y == 100 {
		Star.mark!("inexact power")
		mutant!("mutant:inexact-power-truncated-early", expected, Ok(1.0001))
	}
	if judge(expected, actual, 1) != Allocated {
		crash "a heap allocation went undetected"
	}
	Star.mark!("mutant:allocates")
}

## `Dec.pow` must be exact wherever every partial power is representable,
## within the truncation bound for other integer powers, and within the
## documented envelope of exp(y ln x) for fractional exponents. Inputs the
## contract says crash are not run. Nothing allocates.
test! : Input => Fuzz.Outcome
test! = |input| {
	y = exponent_of(input)
	x = base_of(input)
	base = Dec.from_attos(x)
	exponent = Dec.from_attos(y)
	expected = expectation(x, y)
	run = expected != Crash
	live = Star.live_alloc_count!()
	{ value: actual, stats } = Star.measure!("pow", || if (run) Ok(Dec.pow(base, exponent)) else Err(Skipped))
	if Star.live_alloc_count!() != live {
		crash "Dec.pow left a live allocation"
	}
	failure = judge(expected, actual, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes))
	if failure != Correct {
		crash "Dec.pow ${Str.inspect(failure)} for ${Str.inspect((base, exponent))}: expected ${Str.inspect(expected)}, got ${Str.inspect(actual)}"
	}
	match expected {
		Exact(_) => Star.mark!("exact")
		Near(_, _) => if (whole(y)) Star.mark!("inexact integer power") else Star.mark!("fractional power")
		Crash => Star.mark!("not run")
	}
	witness!(base, exponent, expected, actual)
	Fuzz.keep
}

sample : Dec, Dec -> Input
sample = |x, y| {
	piece = |d| {
		raw = Dec.to_attos(d)
		{ kind: 1, hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap() }
	}
	Input.{ base: piece(x), base_shape: 0, exponent: piece(y), exponent_shape: 4, nudge: 0 }
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "exact-square", revision: "1", make: || sample(1.1, 2) }),
		Fuzz.example({ name: "negative-exponent", revision: "1", make: || sample(2, -1) }),
		Fuzz.example({ name: "repeating-reciprocal", revision: "1", make: || sample(3, -1) }),
		Fuzz.example({ name: "negative-base", revision: "1", make: || sample(-2, 3) }),
		Fuzz.example({ name: "zero-to-the-zero", revision: "1", make: || sample(0, 0) }),
		Fuzz.example({ name: "square-root", revision: "1", make: || sample(4, 0.5) }),
		Fuzz.example({ name: "fractional-exponent", revision: "1", make: || sample(2, 1.5) }),
		Fuzz.example({ name: "large-exact-power", revision: "1", make: || sample(10, 20) }),
		Fuzz.example({ name: "one-to-a-fraction", revision: "1", make: || sample(1, 0.3) }),
		Fuzz.example({ name: "inexact-power", revision: "1", make: || sample(1.000001, 100) }),
		Fuzz.example({ name: "highest-to-one", revision: "1", make: || sample(Dec.highest, 1) }),
		Fuzz.example({ name: "lowest-to-one", revision: "1", make: || sample(Dec.lowest, 1) }),
		Fuzz.example({ name: "huge-exponent-of-one-half", revision: "1", make: || sample(0.5, 100_000_000_000_000_000_000) }),
		Fuzz.example({ name: "project-envelope", revision: "1", make: || sample(1.5, 2.25) }),
		# Zero to a negative power divides by zero, which crashes by contract.
		Fuzz.example({ name: "zero-to-a-negative-power", revision: "1", make: || sample(0, -1) }),
	],
	name: "fdDecPow",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| Str.inspect({ base: Dec.from_attos(base_of(input)), exponent: Dec.from_attos(exponent_of(input)) }),
}).with_goals([
	"pow",
	"exact",
	"inexact integer power",
	"fractional power",
	"not run",
	"exact square",
	"negative exponent",
	"repeating reciprocal",
	"negative base",
	"zero to the zero",
	"square root",
	"fractional exponent",
	"large exact power",
	"one to a fraction",
	"inexact power",
	"mutant:pow-through-f64",
	"mutant:negative-exponent-ignored",
	"mutant:reciprocal-rounds",
	"mutant:pow-drops-sign",
	"mutant:zero-to-the-zero",
	"mutant:fraction-truncated",
	"mutant:fraction-rounded",
	"mutant:fraction-low-precision",
	"mutant:pow-off-by-atto",
	"mutant:one-to-fraction",
	"mutant:inexact-power-truncated-early",
	"mutant:allocates",
])
