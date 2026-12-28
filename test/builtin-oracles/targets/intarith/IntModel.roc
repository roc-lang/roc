import pf.Fuzz
import pf.Star
import OraclePolicy

## Independent references for the integer arithmetic targets.
##
## Each of the ten integer types gets a `Width`: a reference `Model` and the
## conversions from model values to the builtin type. The eight types of at
## most 64 bits are modelled by their exact value in an `I128` (the product of
## two `U64` values goes through `U128`), so overflow is a range test on the
## exact result. `U128` and `I128` are modelled by two `U64` limbs with
## carries, a sign-magnitude representation for exact results, schoolbook
## multiplication on 32-bit halves and binary long division. Bit operations
## are computed one bit at a time with division and remainder by two, never
## with the builtin bitwise operations or bit counts.
##
## Operands are drawn as width-independent `Pick`s (zero, one, minus one,
## lowest, highest, their neighbours, powers of two and their neighbours,
## small values, values of a random bit length and raw random bits), so one
## generated input or named example exercises the same boundary in every
## width.
IntModel :: {}.{

	## A width-independent operand. `kind` selects the shape; `bit` selects a
	## bit position or length, and `hi`/`lo` supply random bits.
	Pick : { kind : U8, bit : U8, hi : U64, lo : U64 }

	pick : Fuzz.Generator(Pick)
	pick = { kind: Fuzz.u8_in(0, 15), bit: Fuzz.u8, hi: Fuzz.u64, lo: Fuzz.u64 }.Fuzz

	## Named picks for deterministic examples.
	zero_pick : Pick
	zero_pick = { kind: 0, bit: 0, hi: 0, lo: 0 }

	one_pick : Pick
	one_pick = { kind: 1, bit: 0, hi: 0, lo: 0 }

	minus_one_pick : Pick
	minus_one_pick = { kind: 2, bit: 0, hi: 0, lo: 0 }

	lowest_pick : Pick
	lowest_pick = { kind: 3, bit: 0, hi: 0, lo: 0 }

	highest_pick : Pick
	highest_pick = { kind: 4, bit: 0, hi: 0, lo: 0 }

	above_lowest_pick : Pick
	above_lowest_pick = { kind: 5, bit: 0, hi: 0, lo: 0 }

	below_highest_pick : Pick
	below_highest_pick = { kind: 6, bit: 0, hi: 0, lo: 0 }

	## 2^bit (modulo the width) minus one, exactly, plus one.
	power_pick : U8, I8 -> Pick
	power_pick = |bit, delta| { kind: if (delta < 0) 7 else if (delta == 0) 8 else 9, bit, hi: 0, lo: 0 }

	## A small value: lo % 256 - 128, wrapped into the width.
	small_pick : I64 -> Pick
	small_pick = |value| { kind: 10, bit: 0, hi: 0, lo: (value + 128).to_u64_wrap() }

	## The low `bit % width + 1` bits of the random limbs.
	masked_pick : U8, U64, U64 -> Pick
	masked_pick = |bit, hi, lo| { kind: 11, bit, hi, lo }

	## The bit width minus `below` (0 to 7): shift counts and exponents at the
	## edge of every width.
	width_pick : U8 -> Pick
	width_pick = |below| { kind: 13, bit: below, hi: 0, lo: 0 }

	raw_pick : U64, U64 -> Pick
	raw_pick = |hi, lo| { kind: 12, bit: 0, hi, lo }

	## An exact result reduced to the width: its value modulo 2^bits, whether
	## the exact result fits, and on overflow whether it lies above the range.
	Exact(m) : { value : m, fits : Bool, above : Bool }

	## Truncated, floored and ceiling quotients, the truncated remainder (sign
	## of the dividend) and the floored modulus (sign of the divisor).
	Quotients(m) : { trunc : Exact(m), floor : Exact(m), ceil : Exact(m), rem : m, modulo : m }

	Power(m) : [Value(m), Overflow, Underflow]

	Order : [Less, Equal, Greater]

	Sign : [Negative, Zero, Positive]

	## The reference for one width, over model values of type `m`. Model
	## values are canonical: equal numbers have equal model values.
	Model(m) : {
		name : Str,
		bits : U8,
		signed : Bool,
		zero : m,
		one : m,
		lowest : m,
		highest : m,
		pick : Pick -> m,
		of_i128 : I128 -> m,
		power : U8 -> m,
		show : m -> Str,
		same : m, m -> Bool,
		compare : m, m -> Order,
		sign : m -> Sign,
		add : m, m -> Exact(m),
		sub : m, m -> Exact(m),
		mul : m, m -> Exact(m),
		divide : m, m -> Try(Quotients(m), [DivByZero]),
		pow : m, m -> Power(m),
		abs_diff : m, m -> m,
		bit_and : m, m -> m,
		bit_or : m, m -> m,
		bit_xor : m, m -> m,
		bit_not : m -> m,
		shl : m, U8 -> m,
		shr : m, U8 -> m,
		shr_zf : m, U8 -> m,
		ones : m -> U8,
		leading : m -> U8,
		trailing : m -> U8,
		odd : m -> Bool,
		progression : m, m, m, Bool -> Try(Progression(m), [Empty]),
	}

	## The members `lower + k * step` (k >= 0) that are at most `upper`
	## (below it when exclusive): how many there are (`Err(Unknown)` past
	## U64.highest) and the last one.
	Progression(m) : { count : Try(U64, [Unknown]), last : m }

	## A model with the conversions into the builtin type `t` and into the
	## unsigned type `u` of the same width (the result of `abs_diff`).
	Width(t, u, m) : { model : Model(m), of : m -> t, of_u : m -> u }

	## Run `body!` and require that it allocates and frees nothing, and that
	## the live allocation count is back to its entry value right after it.
	none! : Str, (() => a) => a
	none! = |label, body!| {
		{ value, stats } = Star.measure!(label, body!)
		if stats.exit_live_allocs != stats.entry_live_allocs or OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.deallocs != 0 or stats.requested_bytes != 0) {
			crash "${label} touched the heap: ${Str.inspect(stats)}"
		}
		value
	}

	## The judge for allocation statistics, exposed so targets can witness that
	## an allocating implementation would be rejected.
	allocates : Star.Stats -> Bool
	allocates = |stats| stats.allocs != 0 or stats.reallocs != 0 or stats.deallocs != 0 or stats.requested_bytes != 0 or stats.exit_live_allocs != stats.entry_live_allocs

	# ---------------------------------------------------------------------
	# Narrow widths: the exact value in an I128.

	pow2_i128 : U8 -> I128
	pow2_i128 = |n| {
		var $p = 1.I128
		var $i = 0.U8
		while $i < n {
			$p = $p * 2
			$i = $i + 1
		}
		$p
	}

	pow2_u128 : U8 -> U128
	pow2_u128 = |n| {
		var $p = 1.U128
		var $i = 0.U8
		while $i < n {
			$p = $p * 2
			$i = $i + 1
		}
		$p
	}

	narrow : Str, U8, Bool -> Model(I128)
	narrow = |name, bits, signed| {
		modulus = pow2_i128(bits)
		lowest = if (signed) 0 - modulus // 2 else 0
		highest = if (signed) modulus // 2 - 1 else modulus - 1
		# The value modulo 2^bits, represented in the width's range.
		wrap = |x| {
			r = I128.mod_by(x, modulus)
			if (r > highest) r - modulus else r
		}
		exact = |x| { value: wrap(x), fits: x >= lowest and x <= highest, above: x > highest }
		# The bit pattern as an unsigned number below 2^bits.
		unsigned = |x| if (x < 0) (x + modulus).to_u128_wrap() else x.to_u128_wrap()
		of_unsigned = |u| wrap(u.to_i128_wrap())
		bit_count = bits.to_u64()
		combine = |x, y, f| {
			var $a = unsigned(x)
			var $b = unsigned(y)
			var $place = 1.U128
			var $acc = 0.U128
			var $i = 0.U64
			while $i < bit_count {
				if f($a % 2 == 1, $b % 2 == 1) {
					$acc = $acc + $place
				}
				$a = $a // 2
				$b = $b // 2
				$place = $place * 2
				$i = $i + 1
			}
			of_unsigned($acc)
		}
		ones = |x| {
			var $a = unsigned(x)
			var $count = 0.U8
			while $a > 0 {
				$count = $count + (if ($a % 2 == 1) 1 else 0)
				$a = $a // 2
			}
			$count
		}
		trailing = |x| {
			var $a = unsigned(x)
			if $a == 0 {
				bits
			} else {
				var $count = 0.U8
				while $a % 2 == 0 {
					$count = $count + 1
					$a = $a // 2
				}
				$count
			}
		}
		leading = |x| {
			var $a = unsigned(x)
			var $used = 0.U8
			while $a > 0 {
				$used = $used + 1
				$a = $a // 2
			}
			bits - $used
		}
		mul = |x, y|
			if bits == 64 and !signed {
				# (2^64 - 1)^2 does not fit in an I128, but fits in a U128.
				p = x.to_u128_wrap() * y.to_u128_wrap()
				fits = p <= highest.to_u128_wrap()
				{ value: (p % modulus.to_u128_wrap()).to_i128_wrap(), fits, above: !fits }
			} else {
				exact(x * y)
			}
		divide = |x, y|
			if y == 0 {
				Err(DivByZero)
			} else {
				q = I128.div_trunc_by(x, y)
				r = x - q * y
				inexact = r != 0
				toward_negative = (r < 0) != (y < 0)
				Ok({
					trunc: exact(q),
					floor: exact(if (inexact and toward_negative) q - 1 else q),
					ceil: exact(if (inexact and !toward_negative) q + 1 else q),
					rem: r,
					modulo: if (inexact and toward_negative) r + y else r,
				})
			}
		pick_value = |p| {
			j = p.bit % bits
			value = match p.kind {
				0 => 0
				1 => 1
				2 => -1
				3 => lowest
				4 => highest
				5 => lowest + 1
				6 => highest - 1
				7 => pow2_i128(j) - 1
				8 => pow2_i128(j)
				9 => pow2_i128(j) + 1
				10 => (p.lo % 256).to_i128() - 128
				11 => (p.lo.to_i128()) % pow2_i128(j + 1)
				13 => bits.to_i128() - (p.bit % 8).to_i128()
				14 => 0 - pow2_i128(j)
				_ => p.lo.to_i128()
			}
			wrap(value)
		}
		model = {
			name,
			bits,
			signed,
			zero: 0,
			one: 1,
			lowest,
			highest,
			pick: pick_value,
			of_i128: wrap,
			power: |j| wrap(pow2_i128(j % bits)),
			show: I128.to_str,
			same: |x, y| x == y,
			compare: |x, y| if (x < y) Less else if (x == y) Equal else Greater,
			sign: |x| if (x < 0) Negative else if (x == 0) Zero else Positive,
			add: |x, y| exact(x + y),
			sub: |x, y| exact(x - y),
			mul,
			divide,
			pow: |base, exponent| power_by_steps(signed, 0.I128, 1, -1, mul, |x, y| x == y, |x| x < 0, |x| x % 2 != 0, |x| if (x >= 0 and x < 256) Ok(x.to_u64_wrap()) else Err(Big), base, exponent),
			abs_diff: |x, y| if (x >= y) x - y else y - x,
			bit_and: |x, y| combine(x, y, |p, q| p and q),
			bit_or: |x, y| combine(x, y, |p, q| p or q),
			bit_xor: |x, y| combine(x, y, |p, q| p != q),
			bit_not: |x| combine(x, x, |p, _| !p),
			shl: |x, s| of_unsigned((unsigned(x) * pow2_u128(s % bits)) % modulus.to_u128_wrap()),
			shr: |x, s| {
				d = pow2_i128(s % bits)
				q = I128.div_trunc_by(x, d)
				if (q * d != x and x < 0) q - 1 else q
			},
			shr_zf: |x, s| of_unsigned(unsigned(x) // pow2_u128(s % bits)),
			ones,
			leading,
			trailing,
			odd: |x| unsigned(x) % 2 == 1,
			progression: |lower, upper, step, inclusive|
				if step <= 0 or lower > upper or (lower == upper and !inclusive) {
					Err(Empty)
				} else {
					top = if (inclusive) upper else upper - 1
					q = (top - lower) // step
					count = q + 1
					Ok({ count: if (count > U64.highest.to_i128()) Err(Unknown) else Ok(count.to_u64_wrap()), last: lower + q * step })
				},
		}
		model
	}

	## Exponentiation by repeated exact multiplication. A base other than 0
	## and ±1 overflows every width within 128 steps, so an exponent that is
	## not a small count (`small` returns `Err`) overflows.
	power_by_steps : Bool, m, m, m, (m, m -> Exact(m)), (m, m -> Bool), (m -> Bool), (m -> Bool), (m -> Try(U64, [Big])), m, m -> Power(m)
	power_by_steps = |signed, zero, one, minus_one, mul, same, negative, odd, small, base, exponent|
		if signed and negative(exponent) {
			if same(base, one) {
				Value(one)
			} else if same(base, minus_one) {
				Value(if (odd(exponent)) minus_one else one)
			} else {
				Underflow
			}
		} else if same(exponent, zero) {
			Value(one)
		} else if same(base, zero) or same(base, one) {
			Value(base)
		} else if signed and same(base, minus_one) {
			Value(if (odd(exponent)) minus_one else one)
		} else {
			match small(exponent) {
				Err(Big) => Overflow
				Ok(count) => {
					var $acc = one
					var $i = 0.U64
					var $fits = Bool.True
					while $i < count and $fits {
						step = mul($acc, base)
						$acc = step.value
						$fits = step.fits
						$i = $i + 1
					}
					if ($fits) Value($acc) else Overflow
				}
			}
		}

	# ---------------------------------------------------------------------
	# Wide widths: two U64 limbs.

	Limbs : { hi : U64, lo : U64 }

	two_32 : U64
	two_32 = 4294967296

	top_bit : U64
	top_bit = 9223372036854775808

	limbs_zero : Limbs
	limbs_zero = { hi: 0, lo: 0 }

	limbs_ones : Limbs
	limbs_ones = { hi: U64.highest, lo: U64.highest }

	## Sum of two limbs and an incoming carry: the low limb and the carry out.
	add_carry : U64, U64, U64 -> (U64, U64)
	add_carry = |a, b, carry_in| {
		s = a.plus_wrap(b)
		c1 = if (s < a) 1 else 0
		t = s.plus_wrap(carry_in)
		c2 = if (t < s) 1 else 0
		(t, c1 + c2)
	}

	## Raw 128-bit sum and the carry out of the top limb.
	limbs_add : Limbs, Limbs -> (Limbs, Bool)
	limbs_add = |a, b| {
		(lo, c) = add_carry(a.lo, b.lo, 0)
		(hi, c_out) = add_carry(a.hi, b.hi, c)
		({ hi, lo }, c_out != 0)
	}

	## Two's complement: (2^128 - 1 - x) + 1, using subtraction from all ones
	## instead of a bitwise complement.
	limbs_negate : Limbs -> Limbs
	limbs_negate = |x| {
		(sum, _) = limbs_add({ hi: U64.highest - x.hi, lo: U64.highest - x.lo }, { hi: 0, lo: 1 })
		sum
	}

	## Raw a - b and whether it borrowed (a < b unsigned).
	limbs_sub : Limbs, Limbs -> (Limbs, Bool)
	limbs_sub = |a, b| {
		(diff, _) = limbs_add(a, limbs_negate(b))
		(diff, limbs_less(a, b))
	}

	## Add or subtract one, wrapping.
	limbs_step : Limbs, I8 -> Limbs
	limbs_step = |x, delta| {
		(result, _) = if (delta < 0) limbs_sub(x, { hi: 0, lo: 1 }) else limbs_add(x, { hi: 0, lo: 1 })
		result
	}

	limbs_less : Limbs, Limbs -> Bool
	limbs_less = |a, b| a.hi < b.hi or (a.hi == b.hi and a.lo < b.lo)

	limbs_is_zero : Limbs -> Bool
	limbs_is_zero = |a| a.hi == 0 and a.lo == 0

	## 64x64 -> 128 bits from 32-bit halves; every partial product fits.
	mul_64 : U64, U64 -> Limbs
	mul_64 = |a, b| {
		a1 = a // two_32
		a0 = a % two_32
		b1 = b // two_32
		b0 = b % two_32
		p00 = a0 * b0
		p01 = a0 * b1
		p10 = a1 * b0
		p11 = a1 * b1
		# middle = p01 + p10 + high half of p00, as a 96-bit value.
		(mid, mid_carry) = add_carry(p01, p10, 0)
		(mid2, mid_carry2) = add_carry(mid, p00 // two_32, 0)
		lo = (mid2 % two_32) * two_32 + p00 % two_32
		hi = p11 + mid2 // two_32 + (mid_carry + mid_carry2) * two_32
		{ hi, lo }
	}

	## Full 256-bit product of two 128-bit magnitudes as (high, low) limbs.
	mul_128 : Limbs, Limbs -> (Limbs, Limbs)
	mul_128 = |a, b| {
		ll = mul_64(a.lo, b.lo)
		lh = mul_64(a.lo, b.hi)
		hl = mul_64(a.hi, b.lo)
		hh = mul_64(a.hi, b.hi)
		# Column 1 (bits 64..127): ll.hi + lh.lo + hl.lo
		(c1a, k1a) = add_carry(ll.hi, lh.lo, 0)
		(c1, k1b) = add_carry(c1a, hl.lo, 0)
		# Column 2: hh.lo + lh.hi + hl.hi + carries
		(c2a, k2a) = add_carry(hh.lo, lh.hi, k1a + k1b)
		(c2, k2b) = add_carry(c2a, hl.hi, 0)
		# Column 3
		c3 = hh.hi + k2a + k2b
		({ hi: c3, lo: c2 }, { hi: c1, lo: ll.lo })
	}

	limbs_double : Limbs -> Limbs
	limbs_double = |a| {
		(sum, _) = limbs_add(a, a)
		sum
	}

	## Halve, shifting `fill` (0 or 1) into the top bit.
	limbs_halve : Limbs, U64 -> Limbs
	limbs_halve = |a, fill| { hi: a.hi // 2 + fill * top_bit, lo: a.lo // 2 + (a.hi % 2) * top_bit }

	## Unsigned binary long division of 128-bit magnitudes, b != 0.
	limbs_divmod : Limbs, Limbs -> (Limbs, Limbs)
	limbs_divmod = |a, b| {
		var $q = limbs_zero
		var $r = limbs_zero
		var $i = 0.U64
		while $i < 128 {
			# Bring down bit (127 - i) of a.
			bit = if $i < 64 {
				(a.hi // pow2_u64(63 - $i)) % 2
			} else {
				(a.lo // pow2_u64(127 - $i)) % 2
			}
			doubled = limbs_double($r)
			# r < b before doubling, so 2r + 1 < 2^129; track the lost bit.
			lost = $r.hi >= top_bit
			$r = { hi: doubled.hi, lo: doubled.lo + bit }
			$q = limbs_double($q)
			if lost or !limbs_less($r, b) {
				(next, _) = limbs_sub($r, b)
				$r = next
				$q = { hi: $q.hi, lo: $q.lo + 1 }
			}
			$i = $i + 1
		}
		($q, $r)
	}

	pow2_u64 : U64 -> U64
	pow2_u64 = |n| {
		var $p = 1.U64
		var $i = 0.U64
		while $i < n {
			$p = $p * 2
			$i = $i + 1
		}
		$p
	}

	## A signed exact value: sign and magnitude, with a flag for a magnitude
	## of 2^128 or more.
	SignMag : { negative : Bool, magnitude : Limbs, huge : Bool }

	wide : Str, Bool -> Model(Limbs)
	wide = |name, signed| {
		negative = |x| signed and x.hi >= top_bit
		decompose = |x| if (negative(x)) { negative: Bool.True, magnitude: limbs_negate(x), huge: Bool.False } else { negative: Bool.False, magnitude: x, huge: Bool.False }
		lowest = if (signed) { hi: top_bit, lo: 0 } else limbs_zero
		highest = if (signed) { hi: top_bit - 1, lo: U64.highest } else limbs_ones
		exact = |v|
			if v.negative and (v.huge or !limbs_is_zero(v.magnitude)) {
				fits = signed and !v.huge and !limbs_less(lowest_magnitude, v.magnitude)
				{ value: limbs_negate(v.magnitude), fits, above: Bool.False }
			} else {
				fits = !v.huge and !limbs_less(highest, v.magnitude)
				{ value: v.magnitude, fits, above: !fits }
			}
		# Exact sum of two sign-magnitude values.
		sum = |x, y|
			if x.negative == y.negative {
				(m, carry) = limbs_add(x.magnitude, y.magnitude)
				{ negative: x.negative, magnitude: m, huge: carry }
			} else if limbs_less(x.magnitude, y.magnitude) {
				(m, _) = limbs_sub(y.magnitude, x.magnitude)
				{ negative: y.negative, magnitude: m, huge: Bool.False }
			} else {
				(m, _) = limbs_sub(x.magnitude, y.magnitude)
				{ negative: x.negative, magnitude: m, huge: Bool.False }
			}
		flip = |v| { ..v, negative: !v.negative }
		compare = |x, y| {
			a = decompose(x)
			b = decompose(y)
			if a.negative != b.negative {
				if (a.negative) Less else Greater
			} else if a.magnitude == b.magnitude {
				Equal
			} else if limbs_less(a.magnitude, b.magnitude) != a.negative {
				Less
			} else {
				Greater
			}
		}
		mul = |x, y| {
			a = decompose(x)
			b = decompose(y)
			(high, low) = mul_128(a.magnitude, b.magnitude)
			exact({ negative: a.negative != b.negative, magnitude: low, huge: !limbs_is_zero(high) })
		}
		plus_one = |v| sum(v, { negative: Bool.False, magnitude: { hi: 0, lo: 1 }, huge: Bool.False })
		divide = |x, y|
			if limbs_is_zero(y) {
				Err(DivByZero)
			} else {
				a = decompose(x)
				b = decompose(y)
				(q, r) = limbs_divmod(a.magnitude, b.magnitude)
				quotient = { negative: a.negative != b.negative, magnitude: q, huge: Bool.False }
				remainder = { negative: a.negative, magnitude: r, huge: Bool.False }
				rem = exact(remainder).value
				inexact = !limbs_is_zero(r)
				if inexact and a.negative != b.negative {
					Ok({ trunc: exact(quotient), floor: exact(flip(plus_one(flip(quotient)))), ceil: exact(quotient), rem, modulo: exact(sum(remainder, b)).value })
				} else if inexact {
					Ok({ trunc: exact(quotient), floor: exact(quotient), ceil: exact(plus_one(quotient)), rem, modulo: rem })
				} else {
					Ok({ trunc: exact(quotient), floor: exact(quotient), ceil: exact(quotient), rem, modulo: rem })
				}
			}
		bit_at = |x, i| if (i < 64) (x.lo // pow2_u64(i)) % 2 else (x.hi // pow2_u64(i - 64)) % 2
		combine = |x, y, f| {
			var $hi = 0.U64
			var $lo = 0.U64
			var $i = 0.U64
			while $i < 128 {
				if f(bit_at(x, $i) == 1, bit_at(y, $i) == 1) {
					if $i < 64 {
						$lo = $lo + pow2_u64($i)
					} else {
						$hi = $hi + pow2_u64($i - 64)
					}
				}
				$i = $i + 1
			}
			{ hi: $hi, lo: $lo }
		}
		ones = |x| {
			var $count = 0.U8
			var $i = 0.U64
			while $i < 128 {
				$count = $count + bit_at(x, $i).to_u8_wrap()
				$i = $i + 1
			}
			$count
		}
		trailing = |x| {
			var $i = 0.U64
			while $i < 128 and bit_at(x, $i) == 0 {
				$i = $i + 1
			}
			$i.to_u8_wrap()
		}
		leading = |x| {
			var $i = 0.U64
			while $i < 128 and bit_at(x, 127 - $i) == 0 {
				$i = $i + 1
			}
			$i.to_u8_wrap()
		}
		repeat = |x, n, f| {
			var $v = x
			var $i = 0.U8
			while $i < n {
				$v = f($v)
				$i = $i + 1
			}
			$v
		}
		power = |j| {
			k = j % 128
			if (k < 64) { hi: 0, lo: pow2_u64(k.to_u64()) } else { hi: pow2_u64(k.to_u64() - 64), lo: 0 }
		}
		of_i128 = |v| {
			# Small constants only: |v| < 2^64.
			magnitude = { hi: 0, lo: (if (v < 0) 0 - v else v).to_u64_wrap() }
			if (v < 0) limbs_negate(magnitude) else magnitude
		}
		low_bits = |hi, lo, n|
			if n >= 128 {
				{ hi, lo }
			} else if n > 64 {
				{ hi: hi % pow2_u64(n.to_u64() - 64), lo }
			} else if n == 64 {
				{ hi: 0, lo }
			} else {
				{ hi: 0, lo: lo % pow2_u64(n.to_u64()) }
			}
		pick_value = |p| {
			j = p.bit % 128
			match p.kind {
				0 => limbs_zero
				1 => { hi: 0, lo: 1 }
				2 => limbs_ones
				3 => lowest
				4 => highest
				5 => limbs_step(lowest, 1)
				6 => limbs_step(highest, -1)
				7 => limbs_step(power(j), -1)
				8 => power(j)
				9 => limbs_step(power(j), 1)
				10 => of_i128((p.lo % 256).to_i128() - 128)
				11 => low_bits(p.hi, p.lo, j + 1)
				13 => { hi: 0, lo: 128 - (p.bit % 8).to_u64() }
				14 => limbs_negate(power(j))
				_ => { hi: p.hi, lo: p.lo }
			}
		}
		minus_one = limbs_ones
		{
			name,
			bits: 128,
			signed,
			zero: limbs_zero,
			one: { hi: 0, lo: 1 },
			lowest,
			highest,
			pick: pick_value,
			of_i128,
			power,
			show: show_limbs,
			same: |x, y| x == y,
			compare,
			sign: |x| if (negative(x)) Negative else if (limbs_is_zero(x)) Zero else Positive,
			add: |x, y| exact(sum(decompose(x), decompose(y))),
			sub: |x, y| exact(sum(decompose(x), flip(decompose(y)))),
			mul,
			divide,
			pow: |base, exponent| power_by_steps(signed, limbs_zero, { hi: 0, lo: 1 }, minus_one, mul, |x, y| x == y, negative, |x| x.lo % 2 == 1, |x| if (x.hi == 0 and x.lo < 256) Ok(x.lo) else Err(Big), base, exponent),
			abs_diff: |x, y| sum(decompose(x), flip(decompose(y))).magnitude,
			bit_and: |x, y| combine(x, y, |p, q| p and q),
			bit_or: |x, y| combine(x, y, |p, q| p or q),
			bit_xor: |x, y| combine(x, y, |p, q| p != q),
			bit_not: |x| combine(x, x, |p, _| !p),
			shl: |x, s| repeat(x, s % 128, limbs_double),
			shr: |x, s| {
				fill = if (negative(x)) 1 else 0
				repeat(x, s % 128, |v| limbs_halve(v, fill))
			},
			shr_zf: |x, s| repeat(x, s % 128, |v| limbs_halve(v, 0)),
			ones,
			leading,
			trailing,
			odd: |x| x.lo % 2 == 1,
			progression: |lower, upper, step, inclusive| {
				order = compare(lower, upper)
				if negative(step) or limbs_is_zero(step) or order == Greater or (order == Equal and !inclusive) {
					Err(Empty)
				} else {
					top = if (inclusive) upper else limbs_step(upper, -1)
					(distance, _) = limbs_sub(top, lower)
					(q, r) = limbs_divmod(distance, step)
					(last, _) = limbs_sub(top, r)
					count = if (q.hi == 0 and q.lo < U64.highest) Ok(q.lo + 1) else Err(Unknown)
					Ok({ count, last })
				}
			},
		}
	}

	lowest_magnitude : Limbs
	lowest_magnitude = { hi: top_bit, lo: 0 }

	hex_digits : U64, U64 -> Str
	hex_digits = |value, count| {
		alphabet = "0123456789abcdef".to_utf8()
		var $v = value
		var $digits = []
		var $i = 0.U64
		while $i < count {
			$digits = $digits.prepend(alphabet.get($v % 16) ?? '0')
			$v = $v // 16
			$i = $i + 1
		}
		Str.from_utf8_lossy($digits)
	}

	show_limbs : Limbs -> Str
	show_limbs = |x| "0x${hex_digits(x.hi, 16)}_${hex_digits(x.lo, 16)}"

	## Little-endian bytes of a limb, by division.
	limb_bytes : U64 -> List(U8)
	limb_bytes = |x| {
		var $v = x
		var $bytes = List.with_capacity(16)
		var $i = 0.U64
		while $i < 8 {
			$bytes = $bytes.append(($v % 256).to_u8_wrap())
			$v = $v // 256
			$i = $i + 1
		}
		$bytes
	}

	u128_of : Limbs -> U128
	u128_of = |x| match U128.from_le_bytes(limb_bytes(x.lo).concat(limb_bytes(x.hi)), 0) {
		Ok(v) => v
		Err(_) => crash "sixteen bytes always decode"
	}

	i128_of : Limbs -> I128
	i128_of = |x| match I128.from_le_bytes(limb_bytes(x.lo).concat(limb_bytes(x.hi)), 0) {
		Ok(v) => v
		Err(_) => crash "sixteen bytes always decode"
	}

	# ---------------------------------------------------------------------
	# The ten widths.

	u8 : Width(U8, U8, I128)
	u8 = { model: narrow("U8", 8, Bool.False), of: I128.to_u8_wrap, of_u: I128.to_u8_wrap }

	i8 : Width(I8, U8, I128)
	i8 = { model: narrow("I8", 8, Bool.True), of: I128.to_i8_wrap, of_u: I128.to_u8_wrap }

	u16 : Width(U16, U16, I128)
	u16 = { model: narrow("U16", 16, Bool.False), of: I128.to_u16_wrap, of_u: I128.to_u16_wrap }

	i16 : Width(I16, U16, I128)
	i16 = { model: narrow("I16", 16, Bool.True), of: I128.to_i16_wrap, of_u: I128.to_u16_wrap }

	u32 : Width(U32, U32, I128)
	u32 = { model: narrow("U32", 32, Bool.False), of: I128.to_u32_wrap, of_u: I128.to_u32_wrap }

	i32 : Width(I32, U32, I128)
	i32 = { model: narrow("I32", 32, Bool.True), of: I128.to_i32_wrap, of_u: I128.to_u32_wrap }

	u64 : Width(U64, U64, I128)
	u64 = { model: narrow("U64", 64, Bool.False), of: I128.to_u64_wrap, of_u: I128.to_u64_wrap }

	i64 : Width(I64, U64, I128)
	i64 = { model: narrow("I64", 64, Bool.True), of: I128.to_i64_wrap, of_u: I128.to_u64_wrap }

	u128 : Width(U128, U128, Limbs)
	u128 = { model: wide("U128", Bool.False), of: u128_of, of_u: u128_of }

	i128 : Width(I128, U128, Limbs)
	i128 = { model: wide("I128", Bool.True), of: i128_of, of_u: u128_of }

	names : List(Str)
	names = ["U8", "I8", "U16", "I16", "U32", "I32", "U64", "I64", "U128", "I128"]

	signed_names : List(Str)
	signed_names = ["I8", "I16", "I32", "I64", "I128"]
}
