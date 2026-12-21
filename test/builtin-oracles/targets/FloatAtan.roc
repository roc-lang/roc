import pf.Star

FloatAtan :: {}.{
	# F32 widens exactly, including signed zero. Compare the bits in the
	# original width, so a ULP is a step in the format under test.
	Width : [Single, Double]
	Result : { unary : F64, angle : F64 }
	Verdict : [Correct, WrongUnary, WrongAngle, WrongNaN, WrongAxis, WrongInfinity, WrongSign, WrongQuadrant]

	bits : Width, F64 -> U64
	bits = |width, value| match width {
		Single => value.to_f32_wrap().to_bits().to_u64()
		Double => value.to_bits()
	}

	near : Width, F64, F64 -> Bool
	near = |width, actual, expected| U64.abs_diff(bits(width, actual), bits(width, expected)) <= 2

	negative : F64 -> Bool
	negative = |x| x.to_bits().bitwise_and(0x8000000000000000) != 0

	# Check the sine and cosine separately. Scale before squaring so the
	# norm stays in [1, sqrt(2)] even for the largest and smallest inputs.
	direction : F64, F64, F64 -> Bool
	direction = |x, y, angle| {
		scale = x.abs().max(y.abs())
		sx = x / scale
		sy = y / scale
		length = (sx * sx + sy * sy).sqrt()
		(angle.sin() - sy / length).abs() <= 3e-15 and (angle.cos() - sx / length).abs() <= 3e-15
	}

	# For |y| < 1 the alternating series brackets atan(y) between
	# y - y^3/3 and y - y^3/3 + y^5/5. Allow four binary64 ULP of y for
	# rounding. This bound is relative, so it also holds for tiny y, where
	# the absolute direction tolerance cannot see a linear approximation.
	series : F64, F64 -> Bool
	series = |y, value| {
		cubic = y - y * y * y / 3
		(value - cubic).abs() <= y.abs() * y * y * y * y / 5 + y.abs() * F64.from_bits(0x3cd0000000000000)
	}

	check : Width, F64, F64, Result -> Verdict
	check = |width, x, y, { unary, angle }| {
		pi = F64.from_bits(0x400921fb54442d18)
		if y.is_nan() {
			return if (unary.is_nan() and angle.is_nan()) Correct else WrongNaN
		}
		if !unary.is_finite() or bits(width, unary.abs()) > bits(width, pi / 2) or negative(unary) != negative(y) {
			return WrongUnary
		}
		if y.is_zero() or y.is_infinite() {
			expected = if (y.is_zero()) 0 else pi / 2
			if bits(width, unary.abs()) != bits(width, expected) {
				return WrongUnary
			}
		} else {
			# The alternating atan series bounds |atan(y) - y| by |y|^3/3.
			# Below 2^-27 it is smaller than half a binary64 ULP.
			if y.abs() < F64.from_bits(0x3e40000000000000) and unary.to_bits() != y.to_bits() {
				return WrongUnary
			}
			if width == Double and !direction(1, y, unary) {
				return WrongUnary
			}
			if width == Double and y.abs() < 0.0625 and !series(y, unary) {
				return WrongUnary
			}
			if width == Single and !near(width, unary, F64.atan(y)) {
				return WrongUnary
			}
		}
		if x.is_nan() {
			return if (angle.is_nan()) Correct else WrongNaN
		}
		if !angle.is_finite() or bits(width, angle.abs()) > bits(width, pi) {
			return WrongAngle
		}
		if negative(angle) != negative(y) {
			return WrongSign
		}

		horizontal = if (negative(x)) pi else 0
		if y.is_zero() or x.is_zero() {
			expected = if (y.is_zero()) horizontal else pi / 2
			return if (bits(width, angle.abs()) == bits(width, expected)) Correct else WrongAxis
		}
		if x.is_infinite() or y.is_infinite() {
			expected = if !y.is_infinite() {
				horizontal
			} else if !x.is_infinite() {
				pi / 2
			} else if negative(x) {
				3 * pi / 4
			} else {
				pi / 4
			}
			return if (bits(width, angle.abs()) == bits(width, expected)) Correct else WrongInfinity
		}

		# Both finite implementations allow two ULP at the vertical axis.
		if !near(width, angle.abs(), pi / 2) and ((angle.abs() > pi / 2) != (x < 0)) {
			return WrongQuadrant
		}
		# At x = 1 the same series bound as for unary atan applies.
		if x == 1 and y.abs() < F64.from_bits(0x3e40000000000000) and angle.to_bits() != y.to_bits() {
			return WrongAngle
		}
		if width == Double and x == 1 and y.abs() < 0.0625 and !series(y, angle) {
			return WrongAngle
		}
		# Rounded binary64 values of atan(1/2) and pi - atan(1/2),
		# obtained using the alternating series and Machin's formula for pi.
		if x == -1 and y == 0.5 {
			if !near(width, unary, F64.from_bits(0x3fddac670561bb4f)) {
				return WrongUnary
			}
			if !near(width, angle, F64.from_bits(0x40056c6e7397f5ae)) {
				return WrongAngle
			}
		}
		if width == Double and !direction(x, y, angle) {
			return WrongAngle
		}
		if width == Single and !near(width, angle, F64.atan2({ x, y })) {
			return WrongAngle
		}
		Correct
	}

	verify! : Width, F64, F64, Result => {}
	verify! = |width, x, y, actual| {
		verdict = check(width, x, y, actual)
		if verdict != Correct {
			crash "arctangent ${Str.inspect(verdict)} for ${Str.inspect({ x, y, actual })}"
		}

		if x == -1 and y == 0.5 {
			Star.mark!("finite vector")
			if check(width, x, y, { ..actual, angle: actual.unary }) != WrongQuadrant {
				crash "accepted a missing quadrant correction"
			}
			Star.mark!("mutant:ignore-negative-x")
			# Three ULP above the rounded answer, just outside the limit.
			biased = match width {
				Single => F32.from_bits(0x402b6377).to_f64()
				Double => F64.from_bits(0x40056c6e7397f5b1)
			}
			if check(width, x, y, { ..actual, angle: biased }) != WrongAngle {
				crash "accepted three ULP of error"
			}
			Star.mark!("mutant:three-ulp")
			if check(width, x, y, { ..actual, unary: y }) != WrongUnary {
				crash "accepted linear approximation outside its range"
			}
			Star.mark!("mutant:linear-atan")
		}
		if x.is_zero() and y.is_zero() {
			if !negative(x) and !negative(y) {
				Star.mark!("positive zero origin")
			}
			if negative(x) and negative(y) {
				Star.mark!("negative zero branch")
				if check(width, x, y, { ..actual, angle: y }) != WrongAxis {
					crash "accepted -0 in place of -pi"
				}
				Star.mark!("mutant:ignore-x-sign-bit")
			}
			if !negative(x) and negative(y) {
				Star.mark!("negative zero result")
				if check(width, x, y, { ..actual, angle: 0 }) != WrongSign {
					crash "accepted positive zero in place of negative zero"
				}
				Star.mark!("mutant:lose-y-sign")
			}
		}
		if x.is_zero() and y == -1 {
			Star.mark!("vertical axis")
		}
		if x.is_infinite() and y.is_infinite() and negative(x) {
			Star.mark!("infinite diagonal")
			if check(width, x, y, { ..actual, angle: actual.unary }) != WrongInfinity {
				crash "accepted pi/2 on the infinite diagonal"
			}
			Star.mark!("mutant:infinite-y-first")
		}
		if x.is_infinite() and y == -1 {
			Star.mark!("infinite x")
		}
		pi = F64.from_bits(0x400921fb54442d18)
		if x == -1 and y.is_zero() and negative(y) {
			Star.mark!("negative zero below the branch cut")
			if check(width, x, y, { ..actual, angle: pi }) != WrongSign {
				crash "accepted +pi for a negative zero y"
			}
			Star.mark!("mutant:ignore-zero-y-sign")
		}
		if x == 0.5 and y == -3 {
			Star.mark!("steep vector")
			if check(width, x, y, { ..actual, angle: -actual.angle }) != WrongSign {
				crash "accepted the wrong half-plane for a steep vector"
			}
			Star.mark!("mutant:steep-half-plane")
			if check(width, x, y, { ..actual, unary: pi / 2 - F64.atan(-1.0 / 3.0) }) != WrongUnary {
				crash "accepted atan(y) = pi/2 - atan(1/y) for negative y"
			}
			Star.mark!("mutant:reciprocal-sign")
		}
		if x == 1 and y == small_y(width) {
			Star.mark!("small argument")
			if check(width, x, y, { ..actual, unary: y }) != WrongUnary {
				crash "accepted atan(y) = y above its exact range"
			}
			Star.mark!("mutant:linear-small-atan")
		}
		if y.is_infinite() and x == 1 {
			Star.mark!("infinite y")
		}
		if y.is_nan() {
			Star.mark!("NaN y")
			if check(width, x, y, { ..actual, angle: 0 }) != WrongNaN {
				crash "accepted a finite angle for NaN"
			}
			Star.mark!("mutant:NaN-to-zero")
		}
		if x.is_nan() and y == 1 {
			Star.mark!("NaN x")
		}
		if x == 1 and bits(width, y) == 1 and bits(width, actual.angle) == 1 {
			Star.mark!("least subnormal")
			if check(width, x, y, { ..actual, angle: 0 }) != WrongAngle {
				crash "accepted flushed subnormal angle"
			}
			Star.mark!("mutant:flush-to-zero")
		}
	}

	## An argument small enough for a linear shortcut, yet where atan(y)
	## rounds away from y: 2^-8 for F32 and 2^-20 for F64.
	small_y : Width -> F64
	small_y = |width| match width {
		Single => F64.from_bits(0x3f70000000000000)
		Double => F64.from_bits(0x3eb0000000000000)
	}

	goals : List(Str)
	goals = [
		"negative zero below the branch cut",
		"steep vector",
		"small argument",
		"mutant:ignore-zero-y-sign",
		"mutant:steep-half-plane",
		"mutant:reciprocal-sign",
		"mutant:linear-small-atan",
		"finite vector",
		"positive zero origin",
		"negative zero branch",
		"negative zero result",
		"vertical axis",
		"infinite diagonal",
		"infinite x",
		"infinite y",
		"NaN x",
		"NaN y",
		"least subnormal",
		"mutant:ignore-negative-x",
		"mutant:three-ulp",
		"mutant:flush-to-zero",
		"mutant:linear-atan",
		"mutant:ignore-x-sign-bit",
		"mutant:lose-y-sign",
		"mutant:infinite-y-first",
		"mutant:NaN-to-zero",
	]
}
