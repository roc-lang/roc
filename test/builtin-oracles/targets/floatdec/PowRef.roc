import HighFloat

## Reference values of `pow` for binary32 and binary64: the exact special
## values of IEEE 754-2019 section 9.2.1 (C99 Annex F.9.4.4), an exact
## power when repeated multiplication loses no bits, and otherwise
## 2^n * exp(f) with y * ln|x| = n ln 2 + f, all in `HighFloat`.
PowRef :: {}.{
	Expected : [Bits(U64), NaN, Value(HighFloat.Approx)]

	Parity : [NotInteger, Even, Odd]

	## Whether a float is an integer, and if so its parity, from its bits.
	parity : HighFloat.Format, U64 -> Parity
	parity = |format, bits| {
		fraction_bits = (format.precision - 1).to_i32()
		magnitude = bits.bitwise_and(format.sign_bit - 1)
		biased = magnitude.shr_zf_wrap(fraction_bits.to_u8_wrap()).to_i32_wrap()
		significand = magnitude.bitwise_and((1.U64).shl_wrap(fraction_bits.to_u8_wrap()) - 1).bitwise_or((1.U64).shl_wrap(fraction_bits.to_u8_wrap()))
		if magnitude > format.infinity {
			NotInteger
		} else if magnitude == 0 {
			Even
		} else if biased == 0 {
			NotInteger
		} else {
			# The value is significand * 2^(biased - bias - fraction_bits).
			drop = fraction_bits - (biased - format.bias)
			if drop < 0 {
				Even
			} else if drop > fraction_bits {
				NotInteger
			} else if significand.bitwise_and((1.U64).shl_wrap(drop.to_u8_wrap()) - 1) != 0 {
				NotInteger
			} else if significand.shr_zf_wrap(drop.to_u8_wrap()).bitwise_and(1) == 1 {
				Odd
			} else {
				Even
			}
		}
	}

	is_zero : HighFloat.Format, U64 -> Bool
	is_zero = |format, bits| bits.bitwise_and(format.sign_bit - 1) == 0

	is_infinite : HighFloat.Format, U64 -> Bool
	is_infinite = |format, bits| bits.bitwise_and(format.sign_bit - 1) == format.infinity

	negative : HighFloat.Format, U64 -> Bool
	negative = |format, bits| bits.bitwise_and(format.sign_bit) != 0

	## The exact special values. A finite nonzero base and exponent with
	## a defined real result fall through to the computed reference.
	special : HighFloat.Format, U64, U64 -> Try(Expected, [General])
	special = |format, x, y| {
		one = HighFloat.round(format, HighFloat.one, Nearest)
		minus_one = one.bitwise_or(format.sign_bit)
		positive_infinity = format.infinity
		odd = parity(format, y) == Odd
		y_negative = negative(format, y)
		if is_zero(format, y) or x == one {
			Ok(Bits(one))
		} else if HighFloat.is_nan(format, x) or HighFloat.is_nan(format, y) {
			Ok(NaN)
		} else if is_zero(format, x) {
			sign = if (odd) x.bitwise_and(format.sign_bit) else 0
			Ok(Bits(sign.bitwise_or(if (y_negative) positive_infinity else 0)))
		} else if is_infinite(format, y) {
			magnitude_below_one = HighFloat.less_in_magnitude(HighFloat.from_bits(format, x), HighFloat.one)
			if x == minus_one {
				Ok(Bits(one))
			} else if magnitude_below_one != y_negative {
				Ok(Bits(0))
			} else {
				Ok(Bits(positive_infinity))
			}
		} else if is_infinite(format, x) {
			sign = if (negative(format, x) and odd) format.sign_bit else 0
			Ok(Bits(sign.bitwise_or(if (y_negative) 0 else positive_infinity)))
		} else if negative(format, x) and parity(format, y) == NotInteger {
			Ok(NaN)
		} else {
			Err(General)
		}
	}

	negligible : HighFloat.Hp, HighFloat.Hp -> Bool
	negligible = |term, sum| term.mant == 0 or term.exp < sum.exp - 130

	## 2 atanh(s) = ln((1 + s) / (1 - s)) by its odd power series.
	atanh2 : HighFloat.Hp -> HighFloat.Hp
	atanh2 = |s| {
		square = HighFloat.mul(s, s)
		var $power = s
		var $sum = s
		var $k = 1.U128
		var $more = s.mant != 0
		while $more {
			$power = HighFloat.mul($power, square)
			term = HighFloat.div_int($power, 2 * $k + 1)
			$sum = HighFloat.add($sum, term)
			$more = !negligible(term, $sum)
			$k = $k + 1
		}
		HighFloat.scale($sum, 1)
	}

	## ln 2 = 2 atanh(1/3).
	ln2 : () -> HighFloat.Hp
	ln2 = || atanh2(HighFloat.div_int(HighFloat.one, 3))

	## ln of a positive value: m * 2^e with m in [sqrt(1/2), sqrt(2)], then
	## ln m = 2 atanh((m - 1) / (m + 1)) with |(m - 1) / (m + 1)| < 0.172.
	ln : HighFloat.Hp, HighFloat.Hp -> HighFloat.Hp
	ln = |value, log2| {
		top = value.exp + 126
		m0 = HighFloat.scale(value, 0 - top)
		two = HighFloat.scale(HighFloat.one, 1)
		(m, e) = if (HighFloat.less_in_magnitude(two, HighFloat.mul(m0, m0))) (HighFloat.scale(m0, -1), top + 1) else (m0, top)
		s = HighFloat.div(HighFloat.sub(m, HighFloat.one), HighFloat.add(m, HighFloat.one))
		HighFloat.add(HighFloat.mul(HighFloat.from_i64(e.to_i64()), log2), atanh2(s))
	}

	## exp(f) for |f| <= 0.35 by its Taylor series.
	exp_series : HighFloat.Hp -> HighFloat.Hp
	exp_series = |f| {
		var $term = HighFloat.one
		var $sum = HighFloat.one
		var $k = 1.U128
		var $more = f.mant != 0
		while $more {
			$term = HighFloat.div_int(HighFloat.mul($term, f), $k)
			$sum = HighFloat.add($sum, $term)
			$more = !negligible($term, $sum)
			$k = $k + 1
		}
		$sum
	}

	## |x|^n by repeated multiplication, or `Err(Inexact)` once any product
	## drops a bit.
	exact_power : HighFloat.Hp, U64 -> Try(HighFloat.Hp, [Inexact])
	exact_power = |base, n| {
		var $result = HighFloat.one
		var $count = 0
		var $exact = Bool.True
		while $count < n and $exact {
			(product, kept) = HighFloat.mul_exact($result, base)
			$result = product
			$exact = kept
			$count = $count + 1
		}
		if ($exact) Ok($result) else Err(Inexact)
	}

	## A small integer exponent's magnitude, if it is at most 64.
	small_integer : HighFloat.Format, U64 -> Try(U64, [NotSmall])
	small_integer = |format, y| {
		value = HighFloat.abs(HighFloat.from_bits(format, y))
		if parity(format, y) == NotInteger or HighFloat.less_in_magnitude(HighFloat.from_i64(64), value) {
			Err(NotSmall)
		} else {
			Ok(HighFloat.floor_i64(value).to_u64_wrap())
		}
	}

	## The magnitude |x|^y for a finite nonzero base and exponent.
	##
	## Error bound: ln|x| and y ln|x| carry under 2^-119 relative error from
	## about forty truncations. For an in-range result |y ln|x|| <= 745, so
	## its absolute error is below 2^-109; the reduction by ln 2 and the
	## exponential series add a few 2^-120 more. 2^-100 relative covers it.
	## Exponents beyond 2^16 in magnitude overflow or underflow every format.
	power_magnitude : HighFloat.Format, U64, U64 -> HighFloat.Approx
	power_magnitude = |format, x, y| {
		base = HighFloat.abs(HighFloat.from_bits(format, x))
		exponent = HighFloat.from_bits(format, y)
		whole_exponent = HighFloat.less_in_magnitude(HighFloat.abs(exponent), HighFloat.from_i64(1048576)) and parity(format, y) != NotInteger
		exact_result =
			if base.mant == HighFloat.unit and whole_exponent {
				# A power of two to an integer power is a power of two.
				Ok(HighFloat.power_of_two((base.exp + 126) * HighFloat.floor_i64(exponent).to_i32_wrap()))
			} else {
				match small_integer(format, y) {
					Ok(n) => if (exponent.negative) Err(Inexact) else exact_power(base, n)
					Err(NotSmall) => Err(Inexact)
				}
			}
		match exact_result {
			Ok(value) => { value, error: HighFloat.zero }
			Err(Inexact) => {
				log2 = ln2()
				t = HighFloat.mul(exponent, ln(base, log2))
				limit = HighFloat.from_i64(65536)
				if HighFloat.less_in_magnitude(limit, t) {
					{ value: HighFloat.power_of_two(if (t.negative) -70000 else 70000), error: HighFloat.zero }
				} else {
					n = HighFloat.floor_i64(HighFloat.add(HighFloat.div(t, log2), HighFloat.scale(HighFloat.one, -1)))
					f = HighFloat.sub(t, HighFloat.mul(HighFloat.from_i64(n), log2))
					value = HighFloat.scale(exp_series(f), n.to_i32_wrap())
					{ value, error: HighFloat.relative(value, 100) }
				}
			}
		}
	}

	expected : HighFloat.Format, U64, U64 -> Expected
	expected = |format, x, y|
		match special(format, x, y) {
			Ok(e) => e
			Err(General) => {
				approx = power_magnitude(format, x, y)
				flip = negative(format, x) and parity(format, y) == Odd
				Value(if (flip) { ..approx, value: HighFloat.negate(approx.value) } else approx)
			}
		}
}
