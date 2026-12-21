app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecFixed
import DecModel
import Limb
import OraclePolicy

## `Dec.sin` and `Dec.cos` at every angle, not only where fdDecTrig asserts
## the envelope. The argument is exact, so the sine is well defined at any
## magnitude; the reference reduces with a 180-bit pi/2.
Input := { angle : DecModel.Piece, shape : U8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{ angle: DecModel.piece, shape: Fuzz.u8_in(0, 1) }.Fuzz
	}
}

angle : Input -> I128
angle = |{ angle: piece, shape }|
	match shape {
		0 => DecModel.attos(piece)
		# A whole number with a power-of-ten magnitude up to 10^20.
		_ => (piece.lo % 1_000 + 1).to_i128() * DecModel.pow10(piece.hi % 18) * DecModel.scale_i
	}

## The envelope documented by the implementation's own tests.
tolerance : U128
tolerance = 50_000

near : Dec, I128 -> Bool
near = |actual, expected| {
	a = Dec.to_attos(actual)
	diff = if (a >= expected) Limb.magnitude(a.minus_wrap(expected)) else Limb.magnitude(expected.minus_wrap(a))
	diff <= tolerance
}

Failure : [Correct, WrongSin, WrongCos, Allocated]

judge : { sin : I128, cos : I128 }, { sin : Dec, cos : Dec }, U64 -> Failure
judge = |r, o, allocations|
	if allocations != 0 {
		Allocated
	} else if !near(o.sin, r.sin) {
		WrongSin
	} else if !near(o.cos, r.cos) {
		WrongCos
	} else {
		Correct
	}

## sin and cos must match the high-precision reference within the 5e-14
## envelope at every angle. Nothing allocates.
test! : Input => Fuzz.Outcome
test! = |input| {
	x = angle(input)
	exact = DecFixed.sin_cos(x)
	r = { sin: DecFixed.to_attos(exact.sin), cos: DecFixed.to_attos(exact.cos) }
	a = Dec.from_attos(x)
	live = Star.live_alloc_count!()
	{ value: o, stats } = Star.measure!("sin cos", || { sin: Dec.sin(a), cos: Dec.cos(a) })
	if Star.live_alloc_count!() != live {
		crash "Dec.sin left a live allocation"
	}
	failure = judge(r, o, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes))
	if failure != Correct {
		crash "Dec ${Str.inspect(failure)} for ${Str.inspect(a)}: observed ${Str.inspect(o)}, reference ${Str.inspect(r)}"
	}
	if x > 1_000_000 * DecModel.scale_i or x < -1_000_000 * DecModel.scale_i {
		Star.mark!("beyond a million")
	}
	if a == 1 {
		Star.mark!("one radian")
		if judge(r, { ..o, sin: o.cos }, 0) != WrongSin {
			crash "swapped sine and cosine went undetected"
		}
		Star.mark!("mutant:sin-cos-swapped")
	}
	Fuzz.keep
}

sample : Dec -> Input
sample = |d| {
	raw = Dec.to_attos(d)
	Input.{ angle: { kind: 1, hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap() }, shape: 0 }
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "one-radian", revision: "1", make: || sample(1) }),
		# Reduction modulo the truncated Dec.tau: the observed sine is
		# -0.349993502171155006, the true one -0.349993502171292952.
		Fuzz.example({ name: "million", revision: "1", make: || sample(1_000_000) }),
		Fuzz.example({ name: "ten-to-the-twenty", revision: "1", make: || sample(100_000_000_000_000_000_000) }),
	],
	name: "fdDecTrigReduction",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| Str.inspect(Dec.from_attos(angle(input))),
}).with_goals(["sin cos", "one radian", "beyond a million", "mutant:sin-cos-swapped"])
