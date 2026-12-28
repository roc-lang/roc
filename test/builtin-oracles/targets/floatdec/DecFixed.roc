import Limb

## High-precision references for the `Dec` transcendental functions.
##
## Reals in [-128, 128) are signed I128 values with 120 fractional bits, so
## each step of a series is accurate to about 2^-120 (7.5e-37), eighteen
## decimal digits beyond `Dec`'s own resolution. Pi comes from Machin's
## formula in 256-bit arithmetic; no constant is copied from the
## implementation. Every product and quotient goes through `Limb`.
DecFixed :: {}.{
	bits : U8
	bits = 120

	one : I128
	one = I128.shl_wrap(1, 120)

	scale : U128
	scale = 1_000_000_000_000_000_000

	sign : Bool, U128 -> I128
	sign = |negative, m| if (negative) 0 - m.to_i128_wrap() else m.to_i128_wrap()

	## Fixed-point product, truncated toward zero.
	mul : I128, I128 -> I128
	mul = |a, b| sign((a < 0) != (b < 0), Limb.shr(Limb.mul(Limb.magnitude(a), Limb.magnitude(b)), bits).lo)

	## Fixed-point quotient, truncated toward zero. The quotient must fit.
	div : I128, I128 -> I128
	div = |a, b| sign((a < 0) != (b < 0), Limb.div(Limb.shl(Limb.from(Limb.magnitude(a)), bits), Limb.magnitude(b)).quotient.lo)

	div_int : I128, U128 -> I128
	div_int = |a, n| sign(a < 0, Limb.magnitude(a) // n)

	## The square root of a non-negative fixed-point value.
	sqrt : I128 -> I128
	sqrt = |a| Limb.isqrt(Limb.shl(Limb.from(Limb.magnitude(a)), bits)).to_i128_wrap()

	## A count of attos as a fixed-point value; requires |x| < 128.
	from_attos : I128 -> I128
	from_attos = |x| sign(x < 0, Limb.div(Limb.shl(Limb.from(Limb.magnitude(x)), bits), scale).quotient.lo)

	## A fixed-point value as the nearest count of attos.
	to_attos : I128 -> I128
	to_attos = |v| {
		half = Limb.from((1.U128).shl_wrap(bits - 1))
		sign(v < 0, Limb.shr(Limb.add(Limb.mul(Limb.magnitude(v), scale), half), bits).lo)
	}

	## atan(1/n) * t for a 256-bit scale t, by the alternating series.
	atan_inverse : Limb.Wide, U128 -> Limb.Wide
	atan_inverse = |t, n| {
		var $power = Limb.div(t, n).quotient
		var $sum = Limb.zero
		var $k = 0.U128
		while $power != Limb.zero {
			term = Limb.div($power, 2 * $k + 1).quotient
			$sum = if ($k % 2 == 0) Limb.add($sum, term) else Limb.sub($sum, term)
			$power = Limb.div($power, n * n).quotient
			$k = $k + 1
		}
		$sum
	}

	## pi/2 * 10^18 * 2^120 from Machin's formula pi/4 = 4 atan(1/5) -
	## atan(1/239), with 64 guard bits that are dropped at the end.
	quarter_turn : Limb.Wide
	quarter_turn = {
		t = Limb.shl(Limb.from(scale), bits + 64)
		guarded = Limb.sub(Limb.shl(atan_inverse(t, 5), 3), Limb.shl(atan_inverse(t, 239), 1))
		Limb.shr(guarded, 64)
	}

	half_pi : I128
	half_pi = Limb.div(quarter_turn, scale).quotient.lo.to_i128_wrap()

	pi : I128
	pi = 2 * half_pi

	## Odd-power series sum_k sign^k s^(2k+1) / (2k+1): atanh when the signs
	## agree and atan when they alternate.
	odd_series : I128, Bool -> I128
	odd_series = |s, alternate| {
		square = mul(s, s)
		var $power = s
		var $sum = 0.I128
		var $k = 0.U128
		while $power != 0 {
			term = div_int($power, 2 * $k + 1)
			$sum = if (alternate and $k % 2 == 1) $sum - term else $sum + term
			$power = mul($power, square)
			$k = $k + 1
		}
		$sum
	}

	ln2 : I128
	ln2 = 2 * odd_series(div(one, 3 * one), Bool.False)

	## sin and cos of |r| <= pi/4 by their Taylor series.
	sin_cos_reduced : I128 -> { sin : I128, cos : I128 }
	sin_cos_reduced = |r| {
		square = mul(r, r)
		var $s_term = r
		var $c_term = one
		var $s_sum = r
		var $c_sum = one
		var $k = 1.U128
		while $s_term != 0 or $c_term != 0 {
			$s_term = 0 - div_int(mul($s_term, square), (2 * $k) * (2 * $k + 1))
			$c_term = 0 - div_int(mul($c_term, square), (2 * $k - 1) * (2 * $k))
			$s_sum = $s_sum + $s_term
			$c_sum = $c_sum + $c_term
			$k = $k + 1
		}
		{ sin: $s_sum, cos: $c_sum }
	}

	## Times a 256-bit value by a U128, modulo 2^256.
	mul_wide : Limb.Wide, U128 -> Limb.Wide
	mul_wide = |w, k| {
		low = Limb.mul(w.lo, k)
		{ hi: low.hi.plus_wrap(Limb.mul(w.hi, k).lo), lo: low.lo }
	}

	## x = k * pi/2 + r with |r| <= pi/4, for a non-negative count of attos.
	## Works on attos * 2^120 throughout, so the reduction error is at most
	## k * 2^-120 * 10^-18, below 10^-33 for every `Dec`.
	reduce : U128 -> { quadrant : U128, r : I128 }
	reduce = |m| {
		numerator = Limb.shl(Limb.from(m), bits)
		# The truncated divisor makes this estimate exact or one too large.
		estimate = Limb.div(Limb.shl(Limb.from(m), 60), Limb.shr(quarter_turn, 60).lo).quotient.lo
		k0 = if (Limb.lte(mul_wide(quarter_turn, estimate), numerator)) estimate else estimate - 1
		rest = Limb.sub(numerator, mul_wide(quarter_turn, k0))
		if Limb.lte(Limb.shl(rest, 1), quarter_turn) {
			{ quadrant: k0 % 4, r: sign(Bool.False, Limb.div(rest, scale).quotient.lo) }
		} else {
			{ quadrant: (k0 + 1) % 4, r: sign(Bool.True, Limb.div(Limb.sub(quarter_turn, rest), scale).quotient.lo) }
		}
	}

	## sin and cos of a `Dec` given in attos, accurate to about 10^-33.
	sin_cos : I128 -> { sin : I128, cos : I128 }
	sin_cos = |x| {
		{ quadrant, r } = reduce(Limb.magnitude(x))
		{ sin: s, cos: c } = sin_cos_reduced(r)
		{ sin: rs, cos: rc } = match quadrant {
			0 => { sin: s, cos: c }
			1 => { sin: c, cos: 0 - s }
			2 => { sin: 0 - s, cos: 0 - c }
			_ => { sin: 0 - c, cos: s }
		}
		{ sin: if (x < 0) 0 - rs else rs, cos: rc }
	}

	## atan of |t| <= 1: halve the angle twice with atan(t) = 2 atan(t / (1 +
	## sqrt(1 + t^2))) so the series argument is below tan(pi/16).
	atan : I128 -> I128
	atan = |t| {
		halve = |u| div(u, one + sqrt(one + mul(u, u)))
		4 * odd_series(halve(halve(t)), Bool.True)
	}

	## asin of a count of attos in [-10^18, 10^18].
	asin : I128 -> I128
	asin = |y| {
		v = from_attos(y)
		if v == one {
			half_pi
		} else if v == 0 - one {
			0 - half_pi
		} else {
			2 * atan(div(v, one + sqrt(one - mul(v, v))))
		}
	}

	bit_length : U128 -> U8
	bit_length = |m| 128 - m.count_leading_zero_bits()

	## ln of a positive count of attos. Normalise x = 2^j * u with u in
	## [1, 2), then ln u = 2 atanh((u - 1) / (u + 1)). The attos are shifted
	## to the top of 128 bits before dividing by 10^18, so even one atto keeps
	## over 120 significant bits.
	ln : I128 -> I128
	ln = |x| {
		m = Limb.magnitude(x)
		up = 127 - bit_length(m)
		q = Limb.div(Limb.shl(Limb.from(m), bits + up), scale).quotient
		length = if (q.hi != 0) 128 + bit_length(q.hi) else bit_length(q.lo)
		down = length - 121
		u = Limb.shr(q, down).lo.to_i128_wrap()
		j = down.to_i128() - up.to_i128()
		j * ln2 + 2 * odd_series(div(u - one, u + one), Bool.False)
	}

	## exp of a fixed-point value, as a count of attos, or `Err(Overflow)`
	## when it exceeds I128. Splits l = k ln2 + r with |r| <= ln2 / 2.
	exp_attos : I128 -> Try(U128, [Overflow])
	exp_attos = |l| {
		k = I128.div_floor_by(l + ln2 // 2, ln2)
		r = l - k * ln2
		var $term = one
		var $sum = one
		var $n = 1.U128
		while $term != 0 {
			$term = div_int(mul($term, r), $n)
			$sum = $sum + $term
			$n = $n + 1
		}
		scaled = Limb.mul($sum.to_u128_wrap(), scale)
		shift = k - 120
		if shift >= 0 {
			Err(Overflow)
		} else if shift <= -256 {
			Ok(0)
		} else {
			# Round to nearest at the last step.
			down = (0 - shift).to_u8_wrap()
			rounded = Limb.shr(Limb.add(scaled, Limb.shl(Limb.from(1), down - 1)), down)
			if (rounded.hi != 0 or rounded.lo > 0x7FFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF) Err(Overflow) else Ok(rounded.lo)
		}
	}

	## A positive real m * 2^e with m normalised to 128 significant bits, for
	## integer powers whose intermediate values exceed the fixed-point range.
	Float : { m : U128, e : I128 }

	normalize : Limb.Wide, I128 -> Float
	normalize = |w, e|
		if w.hi != 0 {
			shift = bit_length(w.hi)
			{ m: Limb.shr(w, shift).lo, e: e + shift.to_i128() }
		} else if w.lo == 0 {
			{ m: 0, e: 0 }
		} else {
			shift = 128 - bit_length(w.lo)
			{ m: w.lo.shl_wrap(shift), e: e - shift.to_i128() }
		}

	## The magnitude of a count of attos as a Float.
	float_of_attos : U128 -> Float
	float_of_attos = |m| normalize(Limb.div(Limb.shl(Limb.from(m), 128), scale).quotient, -128)

	float_mul : Float, Float -> Float
	float_mul = |a, b| normalize(Limb.shr(Limb.mul(a.m, b.m), 128), a.e + b.e + 128)

	## 1 / a, from 2^255 / m.
	float_recip : Float -> Float
	float_recip = |a| normalize(Limb.div({ hi: 0x8000_0000_0000_0000_0000_0000_0000_0000, lo: 0 }, a.m).quotient, -255 - a.e)

	## Raise to a non-negative integer power by squaring; each step loses at
	## most 2^-127 relative.
	float_pow : Float, U128 -> Float
	float_pow = |a, n| {
		var $result = { m: 0x8000_0000_0000_0000_0000_0000_0000_0000, e: -127 }
		var $base = a
		var $rest = n
		while $rest > 0 {
			if $rest % 2 == 1 {
				$result = float_mul($result, $base)
			}
			$base = float_mul($base, $base)
			$rest = $rest // 2
		}
		$result
	}

	## A Float as the nearest count of attos, or `Err(Overflow)` above 2^127.
	float_attos : Float -> Try(U128, [Overflow])
	float_attos = |a| {
		scaled = Limb.mul(a.m, scale)
		if a.m == 0 {
			Ok(0)
		} else if a.e >= 0 {
			Err(Overflow)
		} else if a.e <= -256 {
			Ok(0)
		} else {
			down = (0 - a.e).to_u8_wrap()
			rounded = Limb.shr(Limb.add(scaled, Limb.shl(Limb.from(1), down - 1)), down)
			if (rounded.hi != 0 or rounded.lo > 0x8000_0000_0000_0000_0000_0000_0000_0000) Err(Overflow) else Ok(rounded.lo)
		}
	}
}
