## Fixed-width natural numbers as little-endian lists of 64-bit limbs, just
## enough for pi by Machin's formula and an exact Payne-Hanek-free argument
## reduction by long division. Both operands of a binary operation have the
## same number of limbs.
BigNat :: {}.{
	Nat : List(U64)

	zeros : U64 -> Nat
	zeros = |limbs| List.repeat(0, limbs)

	## `2^shift` in `limbs` limbs.
	power_of_two : U64, U64 -> Nat
	power_of_two = |shift, limbs| put(zeros(limbs), shift // 64, (1.U64).shl_wrap((shift % 64).to_u8_wrap()))

	put : Nat, U64, U64 -> Nat
	put = |n, index, limb|
		match n.set(index, limb) {
			Ok(updated) => updated
			Err(OutOfBounds) => {
				crash "BigNat: limb ${index.to_str()} is outside the number"
			}
		}

	is_zero : Nat -> Bool
	is_zero = |n| n.all(|limb| limb == 0)

	## Double and add one low bit; the top limb's carry is dropped.
	shl1 : Nat, U64 -> Nat
	shl1 = |n, low| {
		var $carry = low
		var $out = List.with_capacity(n.len())
		for limb in n {
			$out = $out.append(limb.shl_wrap(1).bitwise_or($carry))
			$carry = limb.shr_zf_wrap(63)
		}
		$out
	}

	## Whether `a >= b`, comparing from the most significant limb.
	gte : Nat, Nat -> Bool
	gte = |a, b| {
		var $index = a.len()
		var $answer = Bool.True
		var $decided = Bool.False
		while $index > 0 and !$decided {
			$index = $index - 1
			x = a.get($index) ?? 0
			y = b.get($index) ?? 0
			if x != y {
				$answer = x > y
				$decided = Bool.True
			}
		}
		$answer
	}

	## `a - b` for `a >= b`.
	sub : Nat, Nat -> Nat
	sub = |a, b| {
		var $borrow = 0.U64
		var $out = List.with_capacity(a.len())
		var $index = 0
		while $index < a.len() {
			x = a.get($index) ?? 0
			y = b.get($index) ?? 0
			difference = x.minus_wrap(y).minus_wrap($borrow)
			$borrow = if (x < y or (x == y and $borrow == 1)) 1 else 0
			$out = $out.append(difference)
			$index = $index + 1
		}
		$out
	}

	add : Nat, Nat -> Nat
	add = |a, b| {
		var $carry = 0.U128
		var $out = List.with_capacity(a.len())
		var $index = 0
		while $index < a.len() {
			total = (a.get($index) ?? 0).to_u128() + (b.get($index) ?? 0).to_u128() + $carry
			$out = $out.append(total.to_u64_wrap())
			$carry = total.shr_zf_wrap(64)
			$index = $index + 1
		}
		$out
	}

	mul_small : Nat, U64 -> Nat
	mul_small = |a, m| {
		var $carry = 0.U128
		var $out = List.with_capacity(a.len())
		for limb in a {
			total = limb.to_u128() * m.to_u128() + $carry
			$out = $out.append(total.to_u64_wrap())
			$carry = total.shr_zf_wrap(64)
		}
		$out
	}

	## The floor of `a / d` for a nonzero divisor below 2^64, from the top
	## limb down with a remainder below the divisor.
	div_small : Nat, U64 -> Nat
	div_small = |a, d| {
		var $remainder = 0.U128
		var $out = a
		var $index = a.len()
		while $index > 0 {
			$index = $index - 1
			current = $remainder.shl_wrap(64).bitwise_or((a.get($index) ?? 0).to_u128())
			$out = put($out, $index, (current // d.to_u128()).to_u64_wrap())
			$remainder = current % d.to_u128()
		}
		$out
	}

	bit : Nat, U64 -> U64
	bit = |n, index| (n.get(index // 64) ?? 0).shr_zf_wrap((index % 64).to_u8_wrap()).bitwise_and(1)

	bit_length : Nat -> U64
	bit_length = |n| {
		var $index = n.len()
		var $found = 0
		while $index > 0 and $found == 0 {
			$index = $index - 1
			limb = n.get($index) ?? 0
			if limb != 0 {
				$found = $index * 64 + 64 - limb.count_leading_zero_bits().to_u64()
			}
		}
		$found
	}

	shr : Nat, U64 -> Nat
	shr = |n, shift| {
		limbs = shift // 64
		bits = (shift % 64).to_u8_wrap()
		var $out = List.with_capacity(n.len())
		var $index = 0
		while $index < n.len() {
			low = n.get($index + limbs) ?? 0
			high = n.get($index + limbs + 1) ?? 0
			$out = $out.append(if (bits == 0) low else low.shr_zf_wrap(bits).bitwise_or(high.shl_wrap(64 - bits)))
			$index = $index + 1
		}
		$out
	}

	## The lowest 128 bits.
	low_u128 : Nat -> U128
	low_u128 = |n| (n.get(0) ?? 0).to_u128().bitwise_or((n.get(1) ?? 0).to_u128().shl_wrap(64))

	## The top 128 bits and the exponent of their lowest bit.
	top_u128 : Nat -> (U128, U64)
	top_u128 = |n| {
		bits = bit_length(n)
		if (bits <= 128) (low_u128(n), 0) else (low_u128(shr(n, bits - 128)), bits - 128)
	}

	## atan(1/n) * 2^bits by its alternating series. Each power is the floor
	## of 2^bits / n^(2k+1) exactly, since nested floor divisions compose,
	## and each term adds at most two units of truncation.
	atan_inverse : U64, U64, U64 -> Nat
	atan_inverse = |n, bits, limbs| {
		var $power = div_small(power_of_two(bits, limbs), n)
		var $sum = $power
		var $k = 1
		while !is_zero($power) {
			$power = div_small($power, n * n)
			term = div_small($power, 2 * $k + 1)
			$sum = if ($k % 2 == 1) sub($sum, term) else add($sum, term)
			$k = $k + 1
		}
		$sum
	}

	## pi * 2^bits by Machin's formula, 16 atan(1/5) - 4 atan(1/239). For
	## 1200 bits the series truncation stays below 2^14 units.
	pi : U64, U64 -> Nat
	pi = |bits, limbs| sub(mul_small(atan_inverse(5, bits, limbs), 16), mul_small(atan_inverse(239, bits, limbs), 4))
}
