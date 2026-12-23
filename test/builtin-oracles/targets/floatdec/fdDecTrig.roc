app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecFixed
import DecModel
import Limb
import OraclePolicy

## An angle and a ratio in [-1, 1], each composed from a typed piece and a
## shape that pulls it toward the hard cases: the accuracy domain, the
## neighbourhood of a multiple of pi/2, tiny values, and the ends of [-1, 1].
Input := { angle : DecModel.Piece, angle_shape : U8, ratio : DecModel.Piece, ratio_shape : U8, nudge : I8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			angle: DecModel.piece,
			angle_shape: Fuzz.u8_in(0, 3),
			ratio: DecModel.piece,
			ratio_shape: Fuzz.u8_in(0, 4),
			nudge: Fuzz.i8,
		}.Fuzz
	}
}

one : I128
one = DecModel.scale_i

## The envelope is asserted for |x| <= 2^16. `Dec.sin` and `Dec.cos` reduce
## modulo the 18-place constant `Dec.tau`, whose error of 9.3e-19 grows
## with every period: about 1.5e-19 * |x| in all, 9.6e-15 at 2^16, inside
## the 5e-14 envelope, and 1.5e-13 at 10^6, outside it. No accuracy is
## documented for larger angles; fdDecTrigReduction states the accuracy
## there separately.
domain : I128
domain = 65_536 * one

half_pi_attos : I128
half_pi_attos = DecFixed.to_attos(DecFixed.half_pi)

angle : Input -> I128
angle = |{ angle: piece, angle_shape, nudge, .. }| {
	free = DecModel.attos(piece)
	n = nudge.to_i128()
	match angle_shape {
		0 => free
		1 => I128.rem_by(free, domain)
		# Within a nudge of k * pi/2 for |k| <= 20, where sin or cos vanish
		# and tan has a pole.
		2 => {
			k = (piece.lo % 41).to_i128() - 20
			DecFixed.to_attos(k * DecFixed.half_pi) + n
		}
		_ => n * DecModel.pow10(piece.lo % 10)
	}
}

ratio : Input -> I128
ratio = |{ ratio: piece, ratio_shape, nudge, .. }| {
	flip = piece.hi.bitwise_and(1) == 1
	signed = |m| if (flip) 0 - m else m
	match ratio_shape {
		0 => (piece.lo % (2 * one.to_u64_wrap() + 1)).to_i128() - one
		# Within a few hundred attos of -1 or 1.
		1 => signed(one - (nudge.to_i128() % 128).abs())
		2 => signed((piece.lo % 3).to_i128() * one // 2)
		3 => signed((piece.lo % 10_001).to_i128() * 100_000_000_000_000)
		_ => I128.rem_by(DecModel.attos(piece), one + 1)
	}
}

## Tolerances from the envelopes the implementation's own tests document
## in src/builtins/dec.zig: 5e-14 for sin and cos, 1.5e-13 for tan and
## 7.5e-14 for asin and acos.
sin_cos_tolerance : I128
sin_cos_tolerance = 50_000

tan_tolerance : I128
tan_tolerance = 150_000

inverse_tolerance : I128
inverse_tolerance = 75_000

Reference : { sin : I128, cos : I128, tan : Try(I128, [Pole]), asin : I128, acos : I128 }

## The independent high-precision values, rounded to attos.
reference : I128, I128 -> Reference
reference = |x, y| {
	{ sin: s, cos: c } = DecFixed.sin_cos(x)
	asin = DecFixed.asin(y)
	# Away from a pole, sin and cos errors of d move tan by about
	# d * (1 + tan^2), so the tolerance below scales with that.
	tan = if Limb.magnitude(DecFixed.to_attos(c)) < 1_000_000_000 {
		Err(Pole)
	} else {
		ratio_attos = Limb.div(Limb.mul(Limb.magnitude(s), DecModel.scale), Limb.magnitude(c)).quotient
		match Limb.signed((s < 0) != (c < 0), ratio_attos) {
			Ok(t) => Ok(t)
			Err(Overflow) => Err(Pole)
		}
	}
	{
		sin: DecFixed.to_attos(s),
		cos: DecFixed.to_attos(c),
		tan,
		asin: DecFixed.to_attos(asin),
		acos: DecFixed.to_attos(DecFixed.half_pi - asin),
	}
}

Observed : { sin : Dec, cos : Dec, sin_neg : Try(Dec, [Skipped]), cos_neg : Try(Dec, [Skipped]), tan : Try(Dec, [Skipped]), asin : Dec, acos : Dec }

Failure : [Correct, WrongSin, WrongCos, WrongTan, WrongAsin, WrongAcos, Allocated]

near : Dec, I128, I128 -> Bool
near = |actual, expected, tolerance| {
	a = Dec.to_attos(actual)
	diff = if (a >= expected) Limb.magnitude(a.minus_wrap(expected)) else Limb.magnitude(expected.minus_wrap(a))
	a.minus_wrap(expected) != I128.lowest and diff <= tolerance.to_u128_wrap()
}

## The magnitude of a `Dec` is at most one, within the tolerance.
bounded : Dec -> Bool
bounded = |d| {
	a = Dec.to_attos(d)
	a <= one + sin_cos_tolerance and a >= 0 - one - sin_cos_tolerance
}

## sin^2 + cos^2 within 3 * d of one when each carries an error d.
pythagorean : Dec, Dec -> Bool
pythagorean = |s, c| {
	square = |d| Limb.mul(Limb.magnitude(Dec.to_attos(d)), Limb.magnitude(Dec.to_attos(d)))
	total = Limb.div(Limb.add(square(s), square(c)), DecModel.scale).quotient.lo.to_i128_wrap()
	(total - one).abs() <= 3 * sin_cos_tolerance
}

## `Dec.tan` is documented as sine divided by cosine; it must equal the
## exactly truncated quotient of the two observed values.
quotient_of : Dec, Dec -> Try(I128, [Overflow, DivByZero])
quotient_of = |s, c| DecModel.quotient(Dec.to_attos(s), Dec.to_attos(c))

tan_bound : I128 -> I128
tan_bound = |t| {
	square = Limb.div(Limb.mul(Limb.magnitude(t), Limb.magnitude(t)), 1_000_000_000_000_000_000_000_000_000_000_000_000).quotient
	if (square.hi != 0 or square.lo > 1_000_000_000_000_000_000_000) I128.highest else tan_tolerance * (2 + square.lo.to_i128_wrap())
}

judge : I128, I128, Reference, Observed, U64 -> Failure
judge = |x, y, r, o, allocations| {
	inside = x <= domain and x >= 0 - domain
	sin_ok = bounded(o.sin) and (!inside or near(o.sin, r.sin, sin_cos_tolerance))
		and match o.sin_neg {
			Ok(n) => near(n, 0 - Dec.to_attos(o.sin), 2 * sin_cos_tolerance)
			Err(Skipped) => x == I128.lowest
		}
	cos_ok = bounded(o.cos) and pythagorean(o.sin, o.cos) and (!inside or near(o.cos, r.cos, sin_cos_tolerance))
		and match o.cos_neg {
			Ok(n) => near(n, Dec.to_attos(o.cos), 2 * sin_cos_tolerance)
			Err(Skipped) => x == I128.lowest
		}
	tan_ok = match (o.tan, quotient_of(o.sin, o.cos)) {
		(Ok(t), Ok(q)) => {
			exact = Dec.to_attos(t) == q
			accurate = match r.tan {
				Ok(expected) => !inside or near(t, expected, tan_bound(expected))
				Err(Pole) => Bool.True
			}
			exact and accurate
		}
		(Err(Skipped), Err(_)) => Bool.True
		_ => Bool.False
	}
	endpoint = y == one or y == 0 - one
	asin_ok = if (endpoint) Dec.to_attos(o.asin) == r.asin else near(o.asin, r.asin, inverse_tolerance)
	acos_ok = if (endpoint) Dec.to_attos(o.acos) == r.acos else near(o.acos, r.acos, inverse_tolerance)
	if allocations != 0 {
		Allocated
	} else if !sin_ok {
		WrongSin
	} else if !cos_ok {
		WrongCos
	} else if !tan_ok {
		WrongTan
	} else if !asin_ok {
		WrongAsin
	} else if !acos_ok {
		WrongAcos
	} else {
		Correct
	}
}

mutant! : Str, I128, I128, Reference, Observed, Failure => {}
mutant! = |goal, x, y, r, faulty, failure| {
	if judge(x, y, r, faulty, 0) != failure {
		crash "${goal} went undetected for ${Str.inspect((Dec.from_attos(x), Dec.from_attos(y)))}"
	}
	Star.mark!(goal)
}

witness! : I128, I128, Reference, Observed => {}
witness! = |x, y, r, o| {
	a = Dec.from_attos(x)
	b = Dec.from_attos(y)
	if a == 0.5 {
		Star.mark!("half radian")
		mutant!("mutant:sin-cos-swapped", x, y, r, { ..o, sin: o.cos }, WrongSin)
		mutant!("mutant:sin-linear", x, y, r, { ..o, sin: a }, WrongSin)
		mutant!("mutant:cos-two-terms", x, y, r, { ..o, cos: 1 - a * a / 2 }, WrongCos)
	}
	if a == -7.5 {
		Star.mark!("negative angle")
		mutant!("mutant:sin-even", x, y, r, { ..o, sin: Dec.negate(o.sin) }, WrongSin)
		mutant!("mutant:cos-odd", x, y, r, { ..o, cos: Dec.negate(o.cos) }, WrongCos)
	}
	if a == Dec.pi {
		Star.mark!("pi")
		mutant!("mutant:cos-sign-dropped", x, y, r, { ..o, cos: 1 }, WrongCos)
	}
	if a == 1.5 {
		Star.mark!("steep tangent")
		mutant!("mutant:tan-reciprocal", x, y, r, { ..o, tan: Ok(Dec.from_attos(Dec.to_attos(o.cos) * one // Dec.to_attos(o.sin))) }, WrongTan)
		mutant!("mutant:tan-rounds-up", x, y, r, { ..o, tan: Ok(Dec.from_attos(Dec.to_attos(o.tan ?? 0) + 1)) }, WrongTan)
	}
	if a == 100_000 {
		Star.mark!("large angle")
		mutant!("mutant:cos-unbounded", x, y, r, { ..o, cos: 1.5 }, WrongCos)
		mutant!("mutant:sin-loses-quadrant", x, y, r, { ..o, sin: Dec.negate(o.sin), sin_neg: Ok(Dec.negate(o.sin)) }, WrongSin)
	}
	if b == 0.5 {
		Star.mark!("half ratio")
		mutant!("mutant:asin-acos-swapped", x, y, r, { ..o, asin: o.acos }, WrongAsin)
		mutant!("mutant:asin-linear", x, y, r, { ..o, asin: b }, WrongAsin)
		mutant!("mutant:acos-shifted-by-pi", x, y, r, { ..o, acos: o.acos + Dec.pi / 2 }, WrongAcos)
	}
	if b == -1 {
		Star.mark!("negative end")
		mutant!("mutant:asin-endpoint-atto", x, y, r, { ..o, asin: o.asin + Dec.from_attos(1) }, WrongAsin)
		mutant!("mutant:acos-negative-end-zero", x, y, r, { ..o, acos: 0 }, WrongAcos)
	}
	if b == 1 and o.acos == 0 {
		Star.mark!("positive end")
	}
	if judge(x, y, r, o, 1) != Allocated {
		crash "a heap allocation went undetected"
	}
	Star.mark!("mutant:allocates")
}

fits : Try(I128, _) -> Bool
fits = |t|
	match t {
		Ok(_) => Bool.True
		Err(_) => Bool.False
	}

## Within the accuracy domain sin, cos, tan, asin and acos must match the
## high-precision reference within the documented envelopes. Everywhere,
## sin and cos stay in [-1, 1], satisfy sin^2 + cos^2 = 1, are odd and even,
## and tan is exactly their truncated quotient. Nothing allocates.
test! : Input => Fuzz.Outcome
test! = |input| {
	x = angle(input)
	y = ratio(input)
	r = reference(x, y)
	a = Dec.from_attos(x)
	b = Dec.from_attos(y)
	mirrored = x != I128.lowest
	live = Star.live_alloc_count!()
	{ value: pair, stats: pair_stats } = Star.measure!(
		"sin cos",
		|| {
			sin: Dec.sin(a),
			cos: Dec.cos(a),
			sin_neg: if (mirrored) Ok(Dec.sin(Dec.from_attos(0 - x))) else Err(Skipped),
			cos_neg: if (mirrored) Ok(Dec.cos(Dec.from_attos(0 - x))) else Err(Skipped),
			asin: Dec.asin(b),
			acos: Dec.acos(b),
		},
	)
	# Dec.tan crashes by contract when the quotient of its sine and cosine
	# is undefined or overflows.
	run_tan = fits(quotient_of(pair.sin, pair.cos))
	{ value: tan, stats: tan_stats } = Star.measure!("tan", || if (run_tan) Ok(Dec.tan(a)) else Err(Skipped))
	if Star.live_alloc_count!() != live {
		crash "Dec trigonometry left a live allocation"
	}
	o = { sin: pair.sin, cos: pair.cos, sin_neg: pair.sin_neg, cos_neg: pair.cos_neg, tan, asin: pair.asin, acos: pair.acos }
	allocations = OraclePolicy.measured_allocations(pair_stats.allocs + pair_stats.reallocs + pair_stats.requested_bytes + tan_stats.allocs + tan_stats.reallocs + tan_stats.requested_bytes)
	failure = judge(x, y, r, o, allocations)
	if failure != Correct {
		crash "Dec trigonometry ${Str.inspect(failure)} for ${Str.inspect((a, b))}: observed ${Str.inspect(o)}, reference ${Str.inspect(r)}"
	}
	if x > domain or x < 0 - domain {
		Star.mark!("outside the accuracy domain")
	} else {
		Star.mark!("inside the accuracy domain")
	}
	if r.tan == Err(Pole) {
		Star.mark!("near a pole")
	}
	witness!(x, y, r, o)
	Fuzz.keep
}

sample : Dec, Dec -> Input
sample = |x, y| {
	piece = |d| {
		raw = Dec.to_attos(d)
		{ kind: 1, hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap() }
	}
	Input.{ angle: piece(x), angle_shape: 0, ratio: piece(y), ratio_shape: 4, nudge: 0 }
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "half-radian", revision: "1", make: || sample(0.5, 0) }),
		Fuzz.example({ name: "negative-angle", revision: "1", make: || sample(-7.5, 0.5) }),
		Fuzz.example({ name: "pi", revision: "1", make: || sample(Dec.pi, -1) }),
		Fuzz.example({ name: "steep-tangent", revision: "1", make: || sample(1.5, 1) }),
		Fuzz.example({ name: "large-angle", revision: "1", make: || sample(100_000, -0.999999999999999999) }),
		Fuzz.example({ name: "zero", revision: "1", make: || sample(0, 0) }),
		Fuzz.example({ name: "highest", revision: "1", make: || sample(Dec.highest, 0.999999999999999999) }),
		Fuzz.example({ name: "lowest", revision: "1", make: || sample(Dec.lowest, Dec.from_attos(-1)) }),
		Fuzz.example({ name: "domain-edge", revision: "1", make: || sample(65_536, 0.25) }),
		# Dec.half_pi truncated: cos is 4.9e-19, so tan overflows and the
		# reference marks a pole.
		Fuzz.example({ name: "half-pi", revision: "1", make: || sample(1.570796326794896619, 0.1) }),
	],
	name: "fdDecTrig",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| Str.inspect({ angle: Dec.from_attos(angle(input)), ratio: Dec.from_attos(ratio(input)) }),
}).with_goals([
	"sin cos",
	"tan",
	"inside the accuracy domain",
	"outside the accuracy domain",
	"near a pole",
	"half radian",
	"negative angle",
	"pi",
	"steep tangent",
	"large angle",
	"half ratio",
	"negative end",
	"positive end",
	"mutant:sin-cos-swapped",
	"mutant:sin-linear",
	"mutant:cos-two-terms",
	"mutant:sin-even",
	"mutant:cos-odd",
	"mutant:cos-sign-dropped",
	"mutant:tan-reciprocal",
	"mutant:tan-rounds-up",
	"mutant:cos-unbounded",
	"mutant:sin-loses-quadrant",
	"mutant:asin-acos-swapped",
	"mutant:asin-linear",
	"mutant:acos-shifted-by-pi",
	"mutant:asin-endpoint-atto",
	"mutant:acos-negative-end-zero",
	"mutant:allocates",
])
