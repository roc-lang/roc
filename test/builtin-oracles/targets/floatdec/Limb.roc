## Exact unsigned 256-bit arithmetic on two U128 limbs. Reference models
## build on these few operations instead of the builtins they check: every
## step is a 64-bit partial product, a carry or a one-bit shift.
Limb :: {}.{
	Wide : { hi : U128, lo : U128 }

	zero : Wide
	zero = { hi: 0, lo: 0 }

	from : U128 -> Wide
	from = |lo| { hi: 0, lo }

	half_mask : U128
	half_mask = 0xFFFF_FFFF_FFFF_FFFF

	## The exact product, from four 64 x 64 bit partial products.
	mul : U128, U128 -> Wide
	mul = |a, b| {
		a_lo = a.bitwise_and(half_mask)
		a_hi = a.shr_zf_wrap(64)
		b_lo = b.bitwise_and(half_mask)
		b_hi = b.shr_zf_wrap(64)
		low = a_lo * b_lo
		cross_a = a_lo * b_hi
		cross_b = a_hi * b_lo
		# Three terms below 2^64 each: the sum stays below 2^66.
		middle = low.shr_zf_wrap(64) + cross_a.bitwise_and(half_mask) + cross_b.bitwise_and(half_mask)
		{
			hi: a_hi * b_hi + cross_a.shr_zf_wrap(64) + cross_b.shr_zf_wrap(64) + middle.shr_zf_wrap(64),
			lo: low.bitwise_and(half_mask).bitwise_or(middle.shl_wrap(64)),
		}
	}

	## Sum modulo 2^256.
	add : Wide, Wide -> Wide
	add = |a, b| {
		lo = a.lo.plus_wrap(b.lo)
		carry = if (lo < a.lo) 1 else 0
		{ hi: a.hi.plus_wrap(b.hi).plus_wrap(carry), lo }
	}

	## Difference modulo 2^256.
	sub : Wide, Wide -> Wide
	sub = |a, b| {
		borrow = if (a.lo < b.lo) 1 else 0
		{ hi: a.hi.minus_wrap(b.hi).minus_wrap(borrow), lo: a.lo.minus_wrap(b.lo) }
	}

	lte : Wide, Wide -> Bool
	lte = |a, b| a.hi < b.hi or (a.hi == b.hi and a.lo <= b.lo)

	shl : Wide, U8 -> Wide
	shl = |a, n|
		if n == 0 {
			a
		} else if n >= 128 {
			{ hi: a.lo.shl_wrap(n - 128), lo: 0 }
		} else {
			{ hi: a.hi.shl_wrap(n).bitwise_or(a.lo.shr_zf_wrap(128 - n)), lo: a.lo.shl_wrap(n) }
		}

	shr : Wide, U8 -> Wide
	shr = |a, n|
		if n == 0 {
			a
		} else if n >= 128 {
			{ hi: 0, lo: a.hi.shr_zf_wrap(n - 128) }
		} else {
			{ hi: a.hi.shr_zf_wrap(n), lo: a.lo.shr_zf_wrap(n).bitwise_or(a.hi.shl_wrap(128 - n)) }
		}

	bit : Wide, U8 -> U128
	bit = |a, index|
		if index >= 128 {
			a.hi.shr_zf_wrap(index - 128).bitwise_and(1)
		} else {
			a.lo.shr_zf_wrap(index).bitwise_and(1)
		}

	## Restoring binary long division by a positive divisor, one quotient bit
	## per step. The running remainder stays below the divisor, so doubling
	## it can carry out of 128 bits only when the subtraction must happen.
	div : Wide, U128 -> { quotient : Wide, remainder : U128 }
	div = |n, d| {
		if d == 0 {
			crash "Limb.div by zero"
		}
		var $quotient = zero
		var $remainder = 0.U128
		var $index = 255.U8
		var $more = Bool.True
		while $more {
			carry = $remainder >= 0x8000_0000_0000_0000_0000_0000_0000_0000
			doubled = $remainder.shl_wrap(1).bitwise_or(bit(n, $index))
			$quotient = shl($quotient, 1)
			if carry or doubled >= d {
				$remainder = doubled.minus_wrap(d)
				$quotient = { ..$quotient, lo: $quotient.lo.bitwise_or(1) }
			} else {
				$remainder = doubled
			}
			if $index == 0 {
				$more = Bool.False
			} else {
				$index = $index - 1
			}
		}
		{ quotient: $quotient, remainder: $remainder }
	}

	## The largest r with r * r <= n, chosen one bit at a time from the top.
	isqrt : Wide -> U128
	isqrt = |n| {
		var $root = 0.U128
		var $index = 128.U8
		while $index > 0 {
			$index = $index - 1
			candidate = $root.bitwise_or((1.U128).shl_wrap($index))
			if lte(mul(candidate, candidate), n) {
				$root = candidate
			}
		}
		$root
	}

	## The magnitude of a signed value, including 2^127 for I128.lowest.
	magnitude : I128 -> U128
	magnitude = |x| if (x < 0) (0.U128).minus_wrap(x.to_u128_wrap()) else x.to_u128_wrap()

	## A signed magnitude as an I128, or `Err(Overflow)` outside the range.
	signed : Bool, Wide -> Try(I128, [Overflow])
	signed = |negative, m|
		if m.hi != 0 {
			Err(Overflow)
		} else if negative {
			if (m.lo <= 0x8000_0000_0000_0000_0000_0000_0000_0000) Ok((0.U128).minus_wrap(m.lo).to_i128_wrap()) else Err(Overflow)
		} else if m.lo <= 0x7FFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF {
			Ok(m.lo.to_i128_wrap())
		} else {
			Err(Overflow)
		}
}
