import Limb

## A software float with a 127-bit significand and an unbounded exponent,
## the reference arithmetic for the transcendental oracles. Every operation
## truncates once, so each result is within 2^-126 of its exact value
## relative to its magnitude. Nothing here uses binary float arithmetic.
HighFloat :: {}.{

	## `mant * 2^exp`, with `mant` zero or in [2^126, 2^127).
	Hp : { negative : Bool, mant : U128, exp : I32 }

	## The binary interchange format a result is rounded to.
	Format : { precision : U8, bias : I32, sign_bit : U64, infinity : U64 }

	binary64 : Format
	binary64 = { precision: 53, bias: 1023, sign_bit: 0x8000_0000_0000_0000, infinity: 0x7FF0_0000_0000_0000 }

	binary32 : Format
	binary32 = { precision: 24, bias: 127, sign_bit: 0x8000_0000, infinity: 0x7F80_0000 }

	zero : Hp
	zero = { negative: Bool.False, mant: 0, exp: 0 }

	## The significand of 1.
	unit : U128
	unit = 0x4000_0000_0000_0000_0000_0000_0000_0000

	one : Hp
	one = { negative: Bool.False, mant: unit, exp: -126 }

	length : Limb.Wide -> I32
	length = |w|
		if w.hi != 0 {
			256 - w.hi.count_leading_zero_bits().to_i32()
		} else if w.lo != 0 {
			128 - w.lo.count_leading_zero_bits().to_i32()
		} else {
			0
		}

	## Normalize `w * 2^exp`, truncating the bits below the significand.
	normal : Bool, Limb.Wide, I32 -> Hp
	normal = |negative, w, exp| {
		bits = length(w)
		if bits == 0 {
			zero
		} else if bits > 127 {
			shift = bits - 127
			{ negative, mant: Limb.shr(w, shift.to_u8_wrap()).lo, exp: exp + shift }
		} else {
			shift = 127 - bits
			{ negative, mant: Limb.shl(w, shift.to_u8_wrap()).lo, exp: exp - shift }
		}
	}

	## Whether normalizing `w` keeps every bit.
	exact : Limb.Wide -> Bool
	exact = |w| {
		bits = length(w)
		if bits <= 127 {
			Bool.True
		} else {
			shift = (bits - 127).to_u8_wrap()
			Limb.shl(Limb.shr(w, shift), shift) == w
		}
	}

	from_u128 : U128 -> Hp
	from_u128 = |n| normal(Bool.False, Limb.from(n), 0)

	from_i64 : I64 -> Hp
	from_i64 = |n| {
		magnitude = if (n < 0) (0.U128).minus_wrap(n.to_i128().to_u128_wrap()) else n.to_u128_wrap()
		normal(n < 0, Limb.from(magnitude), 0)
	}

	is_zero : Hp -> Bool
	is_zero = |a| a.mant == 0

	negate : Hp -> Hp
	negate = |a| if (a.mant == 0) a else { ..a, negative: !a.negative }

	abs : Hp -> Hp
	abs = |a| { ..a, negative: Bool.False }

	## Multiply by 2^n.
	scale : Hp, I32 -> Hp
	scale = |a, n| if (a.mant == 0) a else { ..a, exp: a.exp + n }

	mul : Hp, Hp -> Hp
	mul = |a, b|
		if a.mant == 0 or b.mant == 0 {
			zero
		} else {
			normal(a.negative != b.negative, Limb.mul(a.mant, b.mant), a.exp + b.exp)
		}

	## A product and whether it was exact.
	mul_exact : Hp, Hp -> (Hp, Bool)
	mul_exact = |a, b|
		if a.mant == 0 or b.mant == 0 {
			(zero, Bool.True)
		} else {
			product = Limb.mul(a.mant, b.mant)
			(normal(a.negative != b.negative, product, a.exp + b.exp), exact(product))
		}

	## Whether |a| < |b|.
	less_in_magnitude : Hp, Hp -> Bool
	less_in_magnitude = |a, b|
		if a.mant == 0 {
			b.mant != 0
		} else if b.mant == 0 {
			Bool.False
		} else {
			a.exp < b.exp or (a.exp == b.exp and a.mant < b.mant)
		}

	## Align the smaller operand below the larger in 256 bits. An operand
	## more than 255 bits below the other is below the truncation error.
	add : Hp, Hp -> Hp
	add = |a, b|
		if a.mant == 0 {
			b
		} else if b.mant == 0 {
			a
		} else {
			(big, small) = if (less_in_magnitude(a, b)) (b, a) else (a, b)
			gap = big.exp - small.exp
			wide_big = { hi: big.mant, lo: 0 }
			wide_small = if (gap > 255) Limb.zero else Limb.shr({ hi: small.mant, lo: 0 }, gap.to_u8_wrap())
			sum = if (big.negative == small.negative) Limb.add(wide_big, wide_small) else Limb.sub(wide_big, wide_small)
			normal(big.negative, sum, big.exp - 128)
		}

	sub : Hp, Hp -> Hp
	sub = |a, b| add(a, negate(b))

	div : Hp, Hp -> Hp
	div = |a, b|
		if b.mant == 0 {
			crash "HighFloat.div by zero"
		} else if a.mant == 0 {
			zero
		} else {
			quotient = Limb.div({ hi: a.mant, lo: 0 }, b.mant).quotient
			normal(a.negative != b.negative, quotient, a.exp - 128 - b.exp)
		}

	div_int : Hp, U128 -> Hp
	div_int = |a, n| div(a, from_u128(n))

	sqrt : Hp -> Hp
	sqrt = |a|
		if a.mant == 0 {
			zero
		} else if a.negative {
			crash "HighFloat.sqrt of a negative value"
		} else {
			wide = { hi: a.mant, lo: 0 }
			exp = a.exp - 128
			(radicand, even) = if (exp % 2 == 0) (wide, exp) else (Limb.shr(wide, 1), exp + 1)
			normal(Bool.False, Limb.from(Limb.isqrt(radicand)), even // 2)
		}

	## The largest integer not above `a`, for |a| < 2^62.
	floor_i64 : Hp -> I64
	floor_i64 = |a| {
		if a.mant == 0 {
			return 0
		}
		shift = 0 - a.exp
		magnitude = if shift <= 0 {
			a.mant.shl_wrap((0 - shift).to_u8_wrap())
		} else if shift >= 128 {
			0
		} else {
			a.mant.shr_zf_wrap(shift.to_u8_wrap())
		}
		inexact = shift > 0 and (shift >= 128 or magnitude.shl_wrap(shift.to_u8_wrap()) != a.mant)
		whole = magnitude.to_i64_wrap()
		if a.negative {
			if (inexact) 0 - whole - 1 else 0 - whole
		} else {
			whole
		}
	}

	## The exact value of a float's bits. NaN and infinities are not values.
	from_bits : Format, U64 -> Hp
	from_bits = |format, bits| {
		fraction_bits = (format.precision - 1)
		hidden = (1.U64).shl_wrap(fraction_bits)
		biased = bits.bitwise_and(format.infinity).shr_zf_wrap(fraction_bits).to_i32_wrap()
		fraction = bits.bitwise_and(hidden - 1)
		negative = bits.bitwise_and(format.sign_bit) != 0
		least = 1 - format.bias - fraction_bits.to_i32()
		if biased == 0 {
			normal(negative, Limb.from(fraction.to_u128()), least)
		} else {
			normal(negative, Limb.from(fraction.bitwise_or(hidden).to_u128()), least + biased - 1)
		}
	}

	## Round to the format: toward negative infinity, toward positive
	## infinity, or to nearest with ties to even. Subnormal results keep
	## the fixed least exponent. Infinity stands in for the value one step
	## above the largest finite float, so a magnitude at or above it rounds
	## to infinity in every direction.
	round : Format, Hp, [Down, Up, Nearest] -> U64
	round = |format, v, mode| {
		sign = if (v.negative) format.sign_bit else 0
		if v.mant == 0 {
			return sign
		}
		fraction_bits = (format.precision - 1).to_i32()
		top = v.exp + 126
		least_normal = 1 - format.bias
		if top > format.bias {
			return sign.bitwise_or(format.infinity)
		}
		ulp = (if (top >= least_normal) top else least_normal) - fraction_bits
		shift = ulp - v.exp
		(kept, rest, half) =
			if shift >= 128 {
				(0.U128, v.mant, 0x8000_0000_0000_0000_0000_0000_0000_0000.U128)
			} else {
				s = shift.to_u8_wrap()
				(v.mant.shr_zf_wrap(s), v.mant.bitwise_and((1.U128).shl_wrap(s) - 1), (1.U128).shl_wrap(s - 1))
			}
		away = match mode {
			Nearest => rest > half or (rest == half and kept.bitwise_and(1) == 1)
			Down => v.negative and rest != 0
			Up => !v.negative and rest != 0
		}
		q = (if (away) kept + 1 else kept).to_u64_wrap()
		magnitude =
			if ulp == least_normal - fraction_bits {
				q
			} else {
				biased = (ulp + fraction_bits + format.bias).to_u64_wrap()
				biased.shl_wrap(fraction_bits.to_u8_wrap()) + q - (1.U64).shl_wrap(fraction_bits.to_u8_wrap())
			}
		sign.bitwise_or(magnitude.min(format.infinity))
	}

	## Float bits mapped to a signed integer whose order is the numeric
	## order, with both zeros at 0. One step is one ULP.
	ordered : Format, U64 -> I64
	ordered = |format, bits| {
		magnitude = bits.bitwise_and(format.sign_bit - 1).to_i64_wrap()
		if (bits.bitwise_and(format.sign_bit) != 0) 0 - magnitude else magnitude
	}

	## All ones across the format's encoding.
	width_mask : Format -> U64
	width_mask = |format| format.sign_bit.shl_wrap(1).minus_wrap(1)

	is_nan : Format, U64 -> Bool
	is_nan = |format, bits| bits.bitwise_and(format.sign_bit - 1) > format.infinity

	## A reference value and an absolute bound on its error.
	Approx : { value : Hp, error : Hp }

	## The ordered range a result within one ULP of the exact value can
	## occupy: every float from the downward rounding of the lowest value
	## the reference allows to the upward rounding of the highest.
	allowed : Format, Approx -> { low : I64, high : I64 }
	allowed = |format, { value, error }| {
		low: ordered(format, round(format, sub(value, error), Down)),
		high: ordered(format, round(format, add(value, error), Up)),
	}

	## The error bound `|value| * 2^-bits`.
	relative : Hp, I32 -> Hp
	relative = |value, bits| if (value.mant == 0) zero else { negative: Bool.False, mant: unit, exp: value.exp + 1 - bits }

	## 2^n as a value.
	power_of_two : I32 -> Hp
	power_of_two = |n| { negative: Bool.False, mant: unit, exp: n - 126 }
}
