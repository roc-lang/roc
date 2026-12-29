## An integer model of IEEE 754 binary floating point with round to nearest,
## ties to even. Values travel as raw bits widened to U64 and decode to an
## exact `sig * 2^exp`. Every operation computes the exact result, or the
## exact result with a jam bit far below the rounding position, and rounds
## once. No float arithmetic is involved, so the model is independent of
## the builtins it checks.
SoftFloat :: {}.{
	Format : { mant : U8, expo : U8 }

	single : Format
	single = { mant: 23, expo: 8 }

	double : Format
	double = { mant: 52, expo: 11 }

	## `Finite(negative, sig, exp)` is exactly `sig * 2^exp` with `sig > 0`.
	Value : [Nan, Inf(Bool), Zero(Bool), Finite(Bool, U128, I64)]

	bias : Format -> I64
	bias = |f| (1.U64).shl_wrap(f.expo - 1).to_i64_wrap() - 1

	max_biased : Format -> U64
	max_biased = |f| (1.U64).shl_wrap(f.expo) - 1

	mant_mask : Format -> U64
	mant_mask = |f| (1.U64).shl_wrap(f.mant) - 1

	sign_bit : Format -> U64
	sign_bit = |f| (1.U64).shl_wrap(f.mant + f.expo)

	## The exponent of the last bit of a subnormal, which is also the last
	## bit of the smallest normal.
	min_lsb : Format -> I64
	min_lsb = |f| 1 - bias(f) - f.mant.to_i64()

	## Build bits from a sign, a biased exponent and a fraction field.
	make : Format, Bool, U64, U64 -> U64
	make = |f, negative, biased, fraction| {
		sign = if (negative) sign_bit(f) else 0
		sign.bitwise_or(biased.shl_wrap(f.mant)).bitwise_or(fraction)
	}

	nan : Format -> U64
	nan = |f| make(f, Bool.False, max_biased(f), (1.U64).shl_wrap(f.mant - 1))

	inf : Format, Bool -> U64
	inf = |f, negative| make(f, negative, max_biased(f), 0)

	zero : Format, Bool -> U64
	zero = |f, negative| make(f, negative, 0, 0)

	is_nan : Format, U64 -> Bool
	is_nan = |f, bits| bits.shr_zf_wrap(f.mant).bitwise_and(max_biased(f)) == max_biased(f) and bits.bitwise_and(mant_mask(f)) != 0

	decode : Format, U64 -> Value
	decode = |f, bits| {
		negative = bits.bitwise_and(sign_bit(f)) != 0
		biased = bits.shr_zf_wrap(f.mant).bitwise_and(max_biased(f))
		fraction = bits.bitwise_and(mant_mask(f))
		if biased == max_biased(f) {
			if (fraction == 0) Inf(negative) else Nan
		} else if biased == 0 {
			if (fraction == 0) Zero(negative) else Finite(negative, fraction.to_u128(), min_lsb(f))
		} else {
			Finite(negative, fraction.bitwise_or((1.U64).shl_wrap(f.mant)).to_u128(), biased.to_i64_wrap() + min_lsb(f) - 1)
		}
	}

	## Below zero: a negative finite value or negative infinity. Neither -0
	## nor NaN is below zero.
	below_zero : Format, U64 -> Bool
	below_zero = |f, bits|
		match decode(f, bits) {
			Finite(n, _, _) => n
			Inf(n) => n
			_ => Bool.False
		}

	bit_length : U128 -> I64
	bit_length = |x| 128 - x.count_leading_zero_bits().to_i64()

	## Shift right by `s >= 1` bits, rounding to nearest with ties to even.
	shift_even : U128, I64 -> U128
	shift_even = |sig, s|
		if s > 128 {
			# sig < 2^128 <= 2^(s - 1), strictly below half of the last bit.
			0
		} else if s == 128 {
			half = 0x8000_0000_0000_0000_0000_0000_0000_0000
			if (sig > half) 1 else 0
		} else {
			n = s.to_u8_wrap()
			kept = sig.shr_zf_wrap(n)
			rest = sig - kept.shl_wrap(n)
			half = (1.U128).shl_wrap(n - 1)
			if (rest > half or (rest == half and kept.bitwise_and(1) == 1)) kept + 1 else kept
		}

	## Round the exact value `sig * 2^exp` once and encode it.
	round : Format, Bool, U128, I64 -> U64
	round = |f, negative, sig, exp|
		if sig == 0 {
			zero(f, negative)
		} else {
			p = f.mant.to_i64() + 1
			lsb = I64.max(exp + bit_length(sig) - p, min_lsb(f))
			shift = lsb - exp
			rounded = if (shift <= 0) sig.shl_wrap((0 - shift).to_u8_wrap()) else shift_even(sig, shift)
			top = (1.U128).shl_wrap(f.mant)
			# Rounding up can carry into one more bit.
			(kept, kept_lsb) = if (rounded == top.shl_wrap(1)) (top, lsb + 1) else (rounded, lsb)
			if kept == 0 {
				zero(f, negative)
			} else if kept < top {
				make(f, negative, 0, kept.to_u64_wrap())
			} else {
				biased = kept_lsb - min_lsb(f) + 1
				if biased >= max_biased(f).to_i64_wrap() {
					inf(f, negative)
				} else {
					make(f, negative, biased.to_u64_wrap(), (kept - top).to_u64_wrap())
				}
			}
		}

	## Shift right, folding every lost bit into the last kept bit.
	jam : U128, I64 -> U128
	jam = |sig, s|
		if s <= 0 {
			sig
		} else if s >= 128 {
			if (sig != 0) 1 else 0
		} else {
			n = s.to_u8_wrap()
			kept = sig.shr_zf_wrap(n)
			if (kept.shl_wrap(n) != sig) kept.bitwise_or(1) else kept
		}

	negate : Format, U64 -> U64
	negate = |f, bits| bits.bitwise_xor(sign_bit(f))

	abs : Format, U64 -> U64
	abs = |f, bits| bits.bitwise_and(sign_bit(f).bitwise_not())

	## Align both significands 66 bits below the larger exponent. The smaller
	## operand loses bits only when the exponents differ by more than 66;
	## then the larger one is normal, so the result keeps at least 13 bits
	## above the jam bit and the jam cannot cross a rounding boundary.
	add : Format, U64, U64 -> U64
	add = |f, x, y| {
		xv = decode(f, x)
		yv = decode(f, y)
		match (xv, yv) {
			(Nan, _) => nan(f)
			(_, Nan) => nan(f)
			(Inf(s), Inf(t)) => if (s == t) inf(f, s) else nan(f)
			(Inf(s), _) => inf(f, s)
			(_, Inf(t)) => inf(f, t)
			(Zero(s), Zero(t)) => zero(f, s and t)
			(Zero(_), _) => y
			(_, Zero(_)) => x
			(Finite(s, a, ea), Finite(t, b, eb)) => {
				base = I64.max(ea, eb) - 66
				align = |sig, e| if (e >= base) sig.shl_wrap((e - base).to_u8_wrap()) else jam(sig, base - e)
				xa = align(a, ea)
				yb = align(b, eb)
				if s == t {
					round(f, s, xa + yb, base)
				} else if xa > yb {
					round(f, s, xa - yb, base)
				} else if yb > xa {
					round(f, t, yb - xa, base)
				} else {
					# Exact cancellation is +0 when rounding to nearest.
					zero(f, Bool.False)
				}
			}
		}
	}

	sub : Format, U64, U64 -> U64
	sub = |f, x, y| if (is_nan(f, y)) nan(f) else add(f, x, negate(f, y))

	mul : Format, U64, U64 -> U64
	mul = |f, x, y| {
		match (decode(f, x), decode(f, y)) {
			(Nan, _) => nan(f)
			(_, Nan) => nan(f)
			(Inf(_), Zero(_)) => nan(f)
			(Zero(_), Inf(_)) => nan(f)
			(Inf(s), Inf(t)) => inf(f, s != t)
			(Inf(s), Finite(t, _, _)) => inf(f, s != t)
			(Finite(s, _, _), Inf(t)) => inf(f, s != t)
			(Zero(s), Zero(t)) => zero(f, s != t)
			(Zero(s), Finite(t, _, _)) => zero(f, s != t)
			(Finite(s, _, _), Zero(t)) => zero(f, s != t)
			(Finite(s, a, ea), Finite(t, b, eb)) => round(f, s != t, a * b, ea + eb)
		}
	}

	## Normalize to exactly 64 significant bits.
	widen : U128, I64 -> (U128, I64)
	widen = |sig, exp| {
		shift = 64 - bit_length(sig)
		(sig.shl_wrap(shift.to_u8_wrap()), exp - shift)
	}

	## The quotient of two 64-bit significands has 64 or 65 bits; the jam bit
	## sits at least 11 bits below the rounding position.
	div : Format, U64, U64 -> U64
	div = |f, x, y| {
		match (decode(f, x), decode(f, y)) {
			(Nan, _) => nan(f)
			(_, Nan) => nan(f)
			(Inf(_), Inf(_)) => nan(f)
			(Zero(_), Zero(_)) => nan(f)
			(Inf(s), Zero(t)) => inf(f, s != t)
			(Inf(s), Finite(t, _, _)) => inf(f, s != t)
			(Zero(s), Inf(t)) => zero(f, s != t)
			(Finite(s, _, _), Inf(t)) => zero(f, s != t)
			(Finite(s, _, _), Zero(t)) => inf(f, s != t)
			(Zero(s), Finite(t, _, _)) => zero(f, s != t)
			(Finite(s, a, ea), Finite(t, b, eb)) => {
				(na, xa) = widen(a, ea)
				(nb, xb) = widen(b, eb)
				numerator = na.shl_wrap(64)
				q = numerator // nb
				r = numerator - q * nb
				sticky = if (r != 0) 1 else 0
				round(f, s != t, q.shl_wrap(1).bitwise_or(sticky), xa - 64 - xb - 1)
			}
		}
	}

	## The largest r with r * r <= n, one bit at a time.
	isqrt : U128 -> U128
	isqrt = |n| {
		var $root = 0.U128
		var $index = 64.U8
		while $index > 0 {
			$index = $index - 1
			candidate = $root.bitwise_or((1.U128).shl_wrap($index))
			if candidate * candidate <= n {
				$root = candidate
			}
		}
		$root
	}

	## Scale the significand to 115 or 116 bits with an even exponent, so
	## the root has at least 57 bits and the jam bit stays below rounding.
	sqrt : Format, U64 -> U64
	sqrt = |f, x|
		match decode(f, x) {
			Nan => nan(f)
			Zero(s) => zero(f, s)
			Inf(s) => if (s) nan(f) else inf(f, Bool.False)
			Finite(Bool.True, _, _) => nan(f)
			Finite(_, a, e) => {
				k0 = 115 - bit_length(a)
				k = if ((e - k0) % 2 == 0) k0 else k0 + 1
				radicand = a.shl_wrap(k.to_u8_wrap())
				root = isqrt(radicand)
				sticky = if (root * root != radicand) 1 else 0
				round(f, Bool.False, root.shl_wrap(1).bitwise_or(sticky), (e - k) // 2 - 1)
			}
		}

	## 2^d mod m by repeated squaring. Operands stay below m < 2^54.
	pow2_mod : I64, U128 -> U128
	pow2_mod = |d, m| {
		var $result = 1 % m
		var $base = 2 % m
		var $left = d
		while $left > 0 {
			if $left % 2 == 1 {
				$result = $result * $base % m
			}
			$base = $base * $base % m
			$left = $left // 2
		}
		$result
	}

	## The IEEE remainder of truncated division (C's fmod): exact, with the
	## sign of the dividend.
	rem : Format, U64, U64 -> U64
	rem = |f, x, y|
		match (decode(f, x), decode(f, y)) {
			(Nan, _) => nan(f)
			(_, Nan) => nan(f)
			(Inf(_), _) => nan(f)
			(_, Zero(_)) => nan(f)
			(_, Inf(_)) => x
			(Zero(_), _) => x
			(Finite(s, a, ea), Finite(_, b, eb)) =>
				if ea >= eb {
					# a * 2^(ea - eb) mod b, at the divisor's exponent.
					r = (a % b) * pow2_mod(ea - eb, b) % b
					round(f, s, r, eb)
				} else if eb - ea >= 64 {
					# |y| >= 2^64 * 2^ea > |x|.
					x
				} else {
					round(f, s, a % b.shl_wrap((eb - ea).to_u8_wrap()), ea)
				}
		}

	## Round to an integral value toward zero or toward negative infinity,
	## keeping the sign of a zero result.
	integral : Format, U64, [Trunc, Floor] -> U64
	integral = |f, x, mode|
		match decode(f, x) {
			Nan => nan(f)
			Finite(s, a, e) =>
				if e >= 0 {
					x
				} else {
					d = 0 - e
					kept = if (d >= 128) 0 else a.shr_zf_wrap(d.to_u8_wrap())
					fraction = if (d >= 128) a != 0 else kept.shl_wrap(d.to_u8_wrap()) != a
					bump = if (mode == Floor and s and fraction) 1 else 0
					round(f, s, kept + bump, 0)
				}
			_ => x
		}
}
