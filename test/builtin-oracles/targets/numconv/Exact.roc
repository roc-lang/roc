## Exact binary floating-point reasoning for the conversion targets. A float
## is decoded from its bits into `m * 2^e`, rounding to a format is done on
## integers with round-half-even, and decimal and binary values are compared
## with arbitrary-precision naturals. Nothing here calls a float builtin.
Exact :: {}.{
	Fmt : { name : Str, frac : U8, exp_bits : U8, bias : I64, total : U8 }

	f32 : Fmt
	f32 = { name: "F32", frac: 23, exp_bits: 8, bias: 127, total: 32 }

	f64 : Fmt
	f64 = { name: "F64", frac: 52, exp_bits: 11, bias: 1023, total: 64 }

	## A finite value is `(-1)^neg * m * 2^e`, `m` including the hidden bit.
	Finite : { neg : Bool, m : U64, e : I64 }
	Class : [Nan, Inf(Bool), Num(Finite)]

	low_mask : U8 -> U64
	low_mask = |n| if (n >= 64) U64.highest else (1.U64).shl_wrap(n) - 1

	classify : U64, Fmt -> Class
	classify = |bits, fmt| {
		neg = bits.shr_zf_wrap(fmt.total - 1).bitwise_and(1) == 1
		field = bits.shr_zf_wrap(fmt.frac).bitwise_and(low_mask(fmt.exp_bits))
		fraction = bits.bitwise_and(low_mask(fmt.frac))
		if field == low_mask(fmt.exp_bits) {
			if (fraction == 0) Inf(neg) else Nan
		} else if field == 0 {
			Num({ neg, m: fraction, e: 1 - fmt.bias - fmt.frac.to_i64() })
		} else {
			Num({ neg, m: fraction.bitwise_or((1.U64).shl_wrap(fmt.frac)), e: field.to_i64_wrap() - fmt.bias - fmt.frac.to_i64() })
		}
	}

	sign_bit : Bool, Fmt -> U64
	sign_bit = |neg, fmt| if (neg) (1.U64).shl_wrap(fmt.total - 1) else 0

	infinity : Bool, Fmt -> U64
	infinity = |neg, fmt| sign_bit(neg, fmt).bitwise_or(low_mask(fmt.exp_bits).shl_wrap(fmt.frac))

	## Bits of the canonical quiet NaN that `to_bits` reports.
	nan : Fmt -> U64
	nan = |fmt| infinity(Bool.False, fmt).bitwise_or((1.U64).shl_wrap(fmt.frac - 1))

	bit_length : U128 -> U8
	bit_length = |x| {
		var $n = 0.U8
		while $n < 128 and x.shr_zf_wrap($n) != 0 {
			$n = $n + 1
		}
		$n
	}

	## Round `(m + sticky) * 2^e` to the format, ties to even, where `sticky`
	## stands for a nonzero fraction below the last bit of `m`. Subnormals
	## and overflow to infinity follow IEEE 754.
	round : Bool, U128, I64, Bool, Fmt -> U64
	round = |neg, m, e, sticky, fmt| {
		if m == 0 {
			return sign_bit(neg, fmt)
		}
		frac = fmt.frac.to_i64()
		emin = 1 - fmt.bias
		top = e + bit_length(m).to_i64() - 1
		lsb0 = if (top >= emin) top - frac else emin - frac
		shift = lsb0 - e
		r = if shift <= 0 {
			m.shl_wrap((0 - shift).to_u8_wrap())
		} else if shift > 128 {
			0
		} else {
			s = shift.to_u8_wrap()
			kept = if (s >= 128) 0 else m.shr_zf_wrap(s)
			half = m.shr_zf_wrap(s - 1).bitwise_and(1) == 1
			rest = sticky or (s >= 2 and m.bitwise_and((1.U128).shl_wrap(s - 1) - 1) != 0)
			if half and (rest or kept.bitwise_and(1) == 1) {
				kept + 1
			} else {
				kept
			}
		}
		precision = (1.U128).shl_wrap(fmt.frac + 1)
		{ sig, lsb } = if (r == precision) { sig: r.shr_zf_wrap(1), lsb: lsb0 + 1 } else { sig: r, lsb: lsb0 }
		hidden = (1.U128).shl_wrap(fmt.frac)
		if sig >= hidden {
			field = lsb + frac + fmt.bias
			if field >= low_mask(fmt.exp_bits).to_i64_wrap() {
				infinity(neg, fmt)
			} else {
				sign_bit(neg, fmt)
					.bitwise_or(field.to_u64_wrap().shl_wrap(fmt.frac))
					.bitwise_or((sig - hidden).to_u64_wrap())
			}
		} else {
			sign_bit(neg, fmt).bitwise_or(sig.to_u64_wrap())
		}
	}

	## Arbitrary-precision naturals: little-endian 32-bit limbs held in U64
	## so products never need a wider type.
	Big : List(U64)

	big : U128 -> Big
	big = |x| {
		var $rest = x
		var $out = []
		while $rest != 0 {
			$out = $out.append($rest.bitwise_and(0xFFFF_FFFF).to_u64_wrap())
			$rest = $rest.shr_zf_wrap(32)
		}
		$out
	}

	trim : Big -> Big
	trim = |a| {
		var $n = a.len()
		while $n > 0 and a.get($n - 1) == Ok(0) {
			$n = $n - 1
		}
		a.take_first($n)
	}

	## Multiply by a factor below 2^32.
	times : Big, U64 -> Big
	times = |a, factor| {
		var $carry = 0.U64
		var $out = List.with_capacity(a.len() + 1)
		for limb in a {
			product = limb * factor + $carry
			$out = $out.append(product.bitwise_and(0xFFFF_FFFF))
			$carry = product.shr_zf_wrap(32)
		}
		if ($carry != 0) $out.append($carry) else $out
	}

	times_pow10 : Big, U64 -> Big
	times_pow10 = |a, n| {
		var $out = a
		var $left = n
		while $left >= 9 {
			$out = times($out, 1_000_000_000)
			$left = $left - 9
		}
		while $left > 0 {
			$out = times($out, 10)
			$left = $left - 1
		}
		$out
	}

	shift_left : Big, U64 -> Big
	shift_left = |a, n| {
		limbs = List.repeat(0, n // 32)
		bits = (n % 32).to_u8_wrap()
		var $carry = 0.U64
		var $out = limbs
		for limb in a {
			wide = limb.shl_wrap(bits).bitwise_or($carry)
			$out = $out.append(wide.bitwise_and(0xFFFF_FFFF))
			$carry = wide.shr_zf_wrap(32)
		}
		if ($carry != 0) $out.append($carry) else $out
	}

	compare_big : Big, Big -> [Less, Equal, Greater]
	compare_big = |x, y| {
		a = trim(x)
		b = trim(y)
		if a.len() != b.len() {
			return if (a.len() < b.len()) Less else Greater
		}
		var $i = a.len()
		while $i > 0 {
			$i = $i - 1
			p = a.get($i) ?? 0
			q = b.get($i) ?? 0
			if p != q {
				return if (p < q) Less else Greater
			}
		}
		Equal
	}

	## Add a value below 2^32.
	plus_small : Big, U64 -> Big
	plus_small = |a, x| {
		var $carry = x
		var $out = List.with_capacity(a.len() + 1)
		for limb in a {
			sum = limb + $carry
			$out = $out.append(sum.bitwise_and(0xFFFF_FFFF))
			$carry = sum.shr_zf_wrap(32)
		}
		if ($carry != 0) $out.append($carry) else $out
	}

	## The value, if it is below 2^128.
	to_u128 : Big -> Try(U128, [TooBig])
	to_u128 = |a| {
		limbs = trim(a)
		if limbs.len() > 4 {
			return Err(TooBig)
		}
		var $out = 0.U128
		var $i = limbs.len()
		while $i > 0 {
			$i = $i - 1
			$out = $out.shl_wrap(32).bitwise_or((limbs.get($i) ?? 0).to_u128())
		}
		Ok($out)
	}

	## Compare `d * 10^k` with `n * 2^e` exactly.
	compare : U128, I64, U128, I64 -> [Less, Equal, Greater]
	compare = |d, k, n, e| compare_scaled(big(d), k, n, e)

	## Compare `d * 10^k` with `n * 2^e` exactly, for a big `d`.
	compare_scaled : Big, I64, U128, I64 -> [Less, Equal, Greater]
	compare_scaled = |d, k, n, e| {
		decimal = if (k >= 0) times_pow10(d, k.to_u64_wrap()) else d
		binary = if (k < 0) times_pow10(big(n), (0 - k).to_u64_wrap()) else big(n)
		left = if (e < 0) shift_left(decimal, (0 - e).to_u64_wrap()) else decimal
		right = if (e > 0) shift_left(binary, e.to_u64_wrap()) else binary
		compare_big(left, right)
	}
}
