import BigNat
import HighFloat
import Limb

## Reference values of sine, cosine, tangent, arcsine and arccosine for
## every finite binary32 and binary64 argument, with explicit error bounds.
## Arguments of at least 1/2 are reduced exactly by long division by pi/2
## to 1200 fractional bits, where pi comes from Machin's formula. The
## reduced argument then feeds Taylor series in `HighFloat`.
TrigRef :: {}.{
	fraction : U64
	fraction = 1200

	limbs : U64
	limbs = 20

	## pi/2 * 2^1200: pi * 2^1220 shifted right by 21 bits. The Machin
	## series error is below 2^14 units of 2^-1220, so the result is within
	## two units of 2^-1200.
	## Computed once per property run and passed down, so no reference
	## recomputes the series.
	Constants : { half_pi_bits : BigNat.Nat, half_pi : HighFloat.Hp, pi : HighFloat.Hp }

	constants : () -> Constants
	constants = || {
		half_pi_bits = BigNat.shr(BigNat.pi(fraction + 20, limbs), 21)
		half_pi = from_nat(Bool.False, half_pi_bits, 0 - fraction.to_i32_wrap())
		{ half_pi_bits, half_pi, pi: HighFloat.scale(half_pi, 1) }
	}

	from_nat : Bool, BigNat.Nat, I32 -> HighFloat.Hp
	from_nat = |negative, n, exp| {
		(top, low) = BigNat.top_u128(n)
		HighFloat.normal(negative, Limb.from(top), exp + low.to_i32_wrap())
	}

	Reduced : { r : HighFloat.Hp, error : HighFloat.Hp, quadrant : U64 }

	## Reduce `m * 2^e >= 1/2` to `r + q * pi/2` with |r| <= pi/4. Only q's
	## two low bits and its length are kept. Each of the q multiples of
	## pi/2 carries at most two units of 2^-1200 of error.
	reduce : BigNat.Nat, U64, I32 -> Reduced
	reduce = |half_pi_bits, m, e| {
		shift = (e + fraction.to_i32_wrap()).to_u64_wrap()
		var $index = shift + 63 - m.count_leading_zero_bits().to_u64()
		var $remainder = BigNat.zeros(limbs)
		var $quadrant = 0
		var $quotient_bits = 0
		var $more = Bool.True
		while $more {
			incoming = if ($index >= shift and $index - shift < 64) m.shr_zf_wrap(($index - shift).to_u8_wrap()).bitwise_and(1) else 0
			doubled = BigNat.shl1($remainder, incoming)
			if BigNat.gte(doubled, half_pi_bits) {
				$remainder = BigNat.sub(doubled, half_pi_bits)
				$quadrant = ($quadrant * 2 + 1) % 4
				if $quotient_bits == 0 {
					$quotient_bits = $index + 1
				}
			} else {
				$remainder = doubled
				$quadrant = ($quadrant * 2) % 4
			}
			if $index == 0 {
				$more = Bool.False
			} else {
				$index = $index - 1
			}
		}
		error = HighFloat.power_of_two($quotient_bits.to_i32_wrap() + 2 - fraction.to_i32_wrap())
		exp = 0 - fraction.to_i32_wrap()
		if BigNat.gte(BigNat.shl1($remainder, 0), half_pi_bits) {
			{ r: from_nat(Bool.True, BigNat.sub(half_pi_bits, $remainder), exp), error, quadrant: ($quadrant + 1) % 4 }
		} else {
			{ r: from_nat(Bool.False, $remainder, exp), error, quadrant: $quadrant }
		}
	}

	## Stop once a term falls 130 bits below the sum.
	negligible : HighFloat.Hp, HighFloat.Hp -> Bool
	negligible = |term, sum| term.mant == 0 or term.exp < sum.exp - 130

	sin_series : HighFloat.Hp -> HighFloat.Hp
	sin_series = |r| {
		square = HighFloat.mul(r, r)
		var $term = r
		var $sum = r
		var $k = 1.U128
		while !negligible($term, $sum) {
			$term = HighFloat.negate(HighFloat.div_int(HighFloat.mul($term, square), (2 * $k) * (2 * $k + 1)))
			$sum = HighFloat.add($sum, $term)
			$k = $k + 1
		}
		$sum
	}

	cos_series : HighFloat.Hp -> HighFloat.Hp
	cos_series = |r| {
		square = HighFloat.mul(r, r)
		var $term = HighFloat.one
		var $sum = HighFloat.one
		var $k = 1.U128
		while !negligible($term, $sum) {
			$term = HighFloat.negate(HighFloat.div_int(HighFloat.mul($term, square), (2 * $k - 1) * (2 * $k)))
			$sum = HighFloat.add($sum, $term)
			$k = $k + 1
		}
		$sum
	}

	## The exact argument split into magnitude bits, or the reduced form.
	Argument : { negative : Bool, reduced : Reduced }

	argument : Constants, HighFloat.Format, U64 -> Argument
	argument = |k, format, bits| {
		value = HighFloat.from_bits(format, bits)
		# Below 1/2 the argument is already within pi/4 and exact.
		if value.mant == 0 or value.exp + 126 < -1 {
			{ negative: value.negative, reduced: { r: HighFloat.abs(value), error: HighFloat.zero, quadrant: 0 } }
		} else {
			fraction_bits = format.precision - 1
			hidden = (1.U64).shl_wrap(fraction_bits)
			biased = bits.bitwise_and(format.infinity).shr_zf_wrap(fraction_bits).to_i32_wrap()
			m = bits.bitwise_and(hidden - 1).bitwise_or(hidden)
			e = biased - format.bias - fraction_bits.to_i32()
			{ negative: value.negative, reduced: reduce(k.half_pi_bits, m, e) }
		}
	}

	## Series results are within 2^-118 of their magnitude; the reduction
	## error passes through unchanged, as both functions are 1-Lipschitz.
	approx : HighFloat.Hp, HighFloat.Hp -> HighFloat.Approx
	approx = |value, reduction_error| { value, error: HighFloat.add(HighFloat.relative(value, 118), reduction_error) }

	signed : Bool, HighFloat.Approx -> HighFloat.Approx
	signed = |negative, a| if (negative) { ..a, value: HighFloat.negate(a.value) } else a

	SinCos : { sin : HighFloat.Approx, cos : HighFloat.Approx }

	sin_cos : Constants, HighFloat.Format, U64 -> SinCos
	sin_cos = |k, format, bits| {
		{ negative, reduced } = argument(k, format, bits)
		s = approx(sin_series(reduced.r), reduced.error)
		c = approx(cos_series(reduced.r), reduced.error)
		minus = |a| signed(Bool.True, a)
		(sine, cosine) = match reduced.quadrant {
			0 => (s, c)
			1 => (c, minus(s))
			2 => (minus(s), minus(c))
			_ => (minus(c), s)
		}
		{ sin: signed(negative, sine), cos: cosine }
	}

	sin : Constants, HighFloat.Format, U64 -> HighFloat.Approx
	sin = |k, format, bits| sin_cos(k, format, bits).sin

	cos : Constants, HighFloat.Format, U64 -> HighFloat.Approx
	cos = |k, format, bits| sin_cos(k, format, bits).cos

	## tan = sin / cos. The relative errors of numerator and denominator
	## add, plus the division's own truncation.
	tan : Constants, HighFloat.Format, U64 -> HighFloat.Approx
	tan = |k, format, bits| {
		{ sin: s, cos: c } = sin_cos(k, format, bits)
		value = HighFloat.div(s.value, c.value)
		spread = HighFloat.add(
			HighFloat.div(s.error, HighFloat.abs(s.value)),
			HighFloat.div(c.error, HighFloat.abs(c.value)),
		)
		{ value, error: HighFloat.add(HighFloat.mul(HighFloat.abs(value), spread), HighFloat.relative(value, 120)) }
	}

	## asin(t) for 0 <= t <= 1/2 by its power series, whose terms shrink by
	## at least a factor of four.
	asin_series : HighFloat.Hp -> HighFloat.Hp
	asin_series = |t| {
		square = HighFloat.mul(t, t)
		var $power = t
		var $sum = t
		var $n = 1.U128
		var $more = t.mant != 0
		while $more {
			$power = HighFloat.div_int(HighFloat.mul(HighFloat.mul($power, square), HighFloat.from_u128(2 * $n - 1)), 2 * $n)
			term = HighFloat.div_int($power, 2 * $n + 1)
			$sum = HighFloat.add($sum, term)
			$more = !negligible(term, $sum)
			$n = $n + 1
		}
		$sum
	}

	half : HighFloat.Hp
	half = HighFloat.scale(HighFloat.one, -1)

	at_most_half : HighFloat.Hp -> Bool
	at_most_half = |a| !HighFloat.less_in_magnitude(half, a)

	## sqrt((1 - |x|) / 2), exact up to the square root's truncation.
	complement_root : HighFloat.Hp -> HighFloat.Hp
	complement_root = |magnitude| HighFloat.sqrt(HighFloat.scale(HighFloat.sub(HighFloat.one, magnitude), -1))

	## Each identity below adds a few truncations to the series; 2^-110 of
	## the result covers them, since every result here is at least a
	## quarter of its largest term.
	inverse : HighFloat.Hp -> HighFloat.Approx
	inverse = |value| { value, error: HighFloat.relative(value, 110) }

	## asin for |x| <= 1: the series below 1/2, and
	## pi/2 - 2 asin(sqrt((1 - |x|) / 2)) above.
	asin : Constants, HighFloat.Format, U64 -> HighFloat.Approx
	asin = |k, format, bits| {
		x = HighFloat.from_bits(format, bits)
		magnitude = HighFloat.abs(x)
		result =
			if at_most_half(magnitude) {
				asin_series(magnitude)
			} else {
				HighFloat.sub(k.half_pi, HighFloat.scale(asin_series(complement_root(magnitude)), 1))
			}
		inverse(if (x.negative) HighFloat.negate(result) else result)
	}

	## acos for |x| <= 1: 2 asin(sqrt((1 - x) / 2)) above 1/2, its mirror
	## pi - 2 asin(sqrt((1 + x) / 2)) below -1/2, and pi/2 - asin(x) between.
	acos : Constants, HighFloat.Format, U64 -> HighFloat.Approx
	acos = |k, format, bits| {
		x = HighFloat.from_bits(format, bits)
		magnitude = HighFloat.abs(x)
		if at_most_half(magnitude) {
			signed_asin = if (x.negative) HighFloat.negate(asin_series(magnitude)) else asin_series(magnitude)
			inverse(HighFloat.sub(k.half_pi, signed_asin))
		} else {
			doubled = HighFloat.scale(asin_series(complement_root(magnitude)), 1)
			inverse(if (x.negative) HighFloat.sub(k.pi, doubled) else doubled)
		}
	}
}
