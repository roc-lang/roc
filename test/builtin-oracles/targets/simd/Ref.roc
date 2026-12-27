import Lanes
import VecCheck

## Reference models of the SIMD operations, written once over lane formats.
## Each function returns a `Model -> List(I128)`: the exact lanes of the
## result, or a one-element list for a scalar result. The defects that the
## targets plant are built here too, from the same pieces, so a realistic
## mistake (the other signedness, the wrong lane width, a count that is not
## masked) is a transformation of a correct model rather than a second
## hand-written one.
Ref :: {}.{
	M : VecCheck.Model
	F : M -> List(I128)

	both : (I128, I128 -> I128) -> F
	both = |f| |m| Lanes.lanewise(m.a, m.b, f)

	each : (I128 -> I128) -> F
	each = |f| |m| m.a.map(f)

	bool : Bool -> I128
	bool = |b| if (b) 1 else 0

	## ---- Defect transformers ----

	## The same operation with its operands exchanged.
	swap : F -> F
	swap = |f| |m| f({ ..m, a: m.b, b: m.a })

	## Read every input as `to` lanes, run the model of `to`, and read the
	## result back as `from` lanes: an instruction of the wrong width or
	## signedness applied to the same bits.
	as_kind : Lanes.Kind, Lanes.Kind, (Lanes.Kind -> F) -> F
	as_kind = |from, to, model| |m| {
		re = |lanes| Lanes.reinterpret(from, to, lanes)
		Lanes.reinterpret(to, from, model(to)({ ..m, a: re(m.a), b: re(m.b), c: re(m.c) }))
	}

	other_sign : Lanes.Kind, (Lanes.Kind -> F) -> F
	other_sign = |k, model| as_kind(k, Lanes.flip(k), model)

	## The same signedness at twice the width, or half for 64-bit lanes.
	other_width : Lanes.Kind, (Lanes.Kind -> F) -> F
	other_width = |k, model| as_kind(k, Lanes.resize(k, if (k.bits == 64) 32 else k.bits * 2), model)

	## A loop that stops one lane early: the last lane of `a` reads as 0.
	short_a : F -> F
	short_a = |f| |m| f({ ..m, a: m.a.set(m.a.len() - 1, 0) ?? m.a })

	## Every result lane's bits inverted.
	inverted : Lanes.Kind, F -> F
	inverted = |k, f| |m| f(m).map(|x| Lanes.wrap(k, -1 - x))

	## ---- Lane-wise arithmetic ----

	plus_wrap : Lanes.Kind -> F
	plus_wrap = |k| both(|x, y| Lanes.wrap(k, x + y))

	minus_wrap : Lanes.Kind -> F
	minus_wrap = |k| both(|x, y| Lanes.wrap(k, x - y))

	plus_saturated : Lanes.Kind -> F
	plus_saturated = |k| both(|x, y| Lanes.clamp(k, x + y))

	minus_saturated : Lanes.Kind -> F
	minus_saturated = |k| both(|x, y| Lanes.clamp(k, x - y))

	negate_wrap : Lanes.Kind -> F
	negate_wrap = |k| each(|x| Lanes.wrap(k, 0 - x))

	## Negation that saturates: `-lowest` becomes `highest`.
	negate_saturated : Lanes.Kind -> F
	negate_saturated = |k| each(|x| Lanes.clamp(k, 0 - x))

	abs_wrap : Lanes.Kind -> F
	abs_wrap = |k| each(|x| Lanes.wrap(k, if (x < 0) 0 - x else x))

	abs_saturated : Lanes.Kind -> F
	abs_saturated = |k| each(|x| Lanes.clamp(k, if (x < 0) 0 - x else x))

	min : Lanes.Kind -> F
	min = |_| both(|x, y| if (x < y) x else y)

	max : Lanes.Kind -> F
	max = |_| both(|x, y| if (x > y) x else y)

	abs_diff : Lanes.Kind -> F
	abs_diff = |_| both(|x, y| if (x > y) x - y else y - x)

	avg_rounded : Lanes.Kind -> F
	avg_rounded = |_| both(|x, y| (x + y + 1).div_floor_by(2))

	avg_truncated : Lanes.Kind -> F
	avg_truncated = |_| both(|x, y| (x + y).div_floor_by(2))

	## A rounding average whose sum wrapped at the lane width first.
	avg_wrapped : Lanes.Kind -> F
	avg_wrapped = |k| both(|x, y| (Lanes.wrap(k, x + y + 1)).div_floor_by(2))

	times_wrap : Lanes.Kind -> F
	times_wrap = |k| both(
		|x, y| {
			# Multiply the bit patterns in U128, where even two 64-bit patterns fit.
			product = Lanes.pattern(k, x).to_u128_wrap() * Lanes.pattern(k, y).to_u128_wrap()
			Lanes.wrap(k, (product % Lanes.pow2u(k.bits)).to_i128_wrap())
		},
	)

	## The high `bits` of the exact product.
	times_high : Lanes.Kind -> F
	times_high = |k| both(|x, y| Lanes.floor_shr(x * y, k.bits))

	## `saturate((2ab + 2^15) >> 16)`.
	q15 : Lanes.Kind -> F
	q15 = |k| both(|x, y| Lanes.clamp(k, Lanes.floor_shr(2 * x * y + 32768, 16)))

	q15_truncated : Lanes.Kind -> F
	q15_truncated = |k| both(|x, y| Lanes.clamp(k, Lanes.floor_shr(2 * x * y, 16)))

	q15_wrapped : Lanes.Kind -> F
	q15_wrapped = |k| both(|x, y| Lanes.wrap(k, Lanes.floor_shr(2 * x * y + 32768, 16)))

	## ---- Bitwise ----

	bitwise : Lanes.Kind, (Bool, Bool -> Bool) -> F
	bitwise = |k, op| |m| {
		bits = Lanes.unpack(Lanes.u8, Lanes.pack(k, m.a)).map2(Lanes.unpack(Lanes.u8, Lanes.pack(k, m.b)), |x, y| by_bit(x, y, op))
		Lanes.reinterpret(Lanes.u8, k, bits)
	}

	## Combine two byte values bit by bit with a truth table.
	by_bit : I128, I128, (Bool, Bool -> Bool) -> I128
	by_bit = |x, y, op| {
		var $out = 0.I128
		var $weight = 1.I128
		var $i = 0.U64
		while $i < 8 {
			bx = (Lanes.pattern(Lanes.u8, x) // $weight) % 2 == 1
			by = (Lanes.pattern(Lanes.u8, y) // $weight) % 2 == 1
			if op(bx, by) {
				$out = $out + $weight
			}
			$weight = $weight * 2
			$i = $i + 1
		}
		$out
	}

	bitwise_and : Lanes.Kind -> F
	bitwise_and = |k| bitwise(k, |x, y| x and y)

	bitwise_or : Lanes.Kind -> F
	bitwise_or = |k| bitwise(k, |x, y| x or y)

	bitwise_xor : Lanes.Kind -> F
	bitwise_xor = |k| bitwise(k, |x, y| x != y)

	bitwise_not : Lanes.Kind -> F
	bitwise_not = |k| each(|x| Lanes.wrap(k, -1 - x))

	## Bits of `b` where `a` has ones and of `c` where it has zeros.
	bit_select : Lanes.Kind -> F
	bit_select = |k| |m| {
		picked = bitwise(k, |mask, from_b| mask and from_b)(m)
		kept = bitwise(k, |mask, from_c| !mask and from_c)({ ..m, b: m.c })
		bitwise_or(k)({ ..m, a: picked, b: kept })
	}

	## ---- Comparisons producing masks ----

	compare : Lanes.Kind, (I128, I128 -> Bool) -> F
	compare = |k, op| both(|x, y| Lanes.mask(k, op(x, y)))

	eq_lanes : Lanes.Kind -> F
	eq_lanes = |k| compare(k, |x, y| x == y)

	gt_lanes : Lanes.Kind -> F
	gt_lanes = |k| compare(k, |x, y| x > y)

	gte_lanes : Lanes.Kind -> F
	gte_lanes = |k| compare(k, |x, y| x >= y)

	lt_lanes : Lanes.Kind -> F
	lt_lanes = |k| compare(k, |x, y| x < y)

	lte_lanes : Lanes.Kind -> F
	lte_lanes = |k| compare(k, |x, y| x <= y)

	## ---- Mask reductions ----

	bitmask : Lanes.Kind -> F
	bitmask = |k| |m| [m.a.fold_rev(0, |x, acc| acc * 2 + bool(Lanes.top_bit(k, x)))]

	## A bitmask built with lane 0 in the highest bit.
	bitmask_reversed : Lanes.Kind -> F
	bitmask_reversed = |k| |m| bitmask(k)({ ..m, a: m.a.rev() })

	## A bitmask that tests each lane's lowest bit instead of its highest.
	bitmask_low_bit : Lanes.Kind -> F
	bitmask_low_bit = |k| |m| [m.a.fold_rev(0, |x, acc| acc * 2 + bool(Lanes.pattern(k, x) % 2 == 1))]

	any_lanes_set : Lanes.Kind -> F
	any_lanes_set = |k| |m| [bool(m.a.any(|x| Lanes.top_bit(k, x)))]

	all_lanes_set : Lanes.Kind -> F
	all_lanes_set = |k| |m| [bool(m.a.all(|x| Lanes.top_bit(k, x)))]

	## A mask test that reads each lane's lowest bit.
	any_low_bit : Lanes.Kind -> F
	any_low_bit = |k| |m| [bool(m.a.any(|x| Lanes.pattern(k, x) % 2 == 1))]

	all_low_bit : Lanes.Kind -> F
	all_low_bit = |k| |m| [bool(m.a.all(|x| Lanes.pattern(k, x) % 2 == 1))]

	is_eq : Lanes.Kind -> F
	is_eq = |_| |m| [bool(m.a == m.b)]

	## Equality of the low 64 bits only.
	is_eq_low_half : Lanes.Kind -> F
	is_eq_low_half = |k| |m| [bool(Lanes.pack(k, m.a) % Lanes.pow2u(64) == Lanes.pack(k, m.b) % Lanes.pow2u(64))]

	## ---- Shifts ----

	## The count reduced modulo the lane width, as the operations specify.
	masked : Lanes.Kind, U8 -> U64
	masked = |k, count| count.to_u64() % k.bits

	shl : Lanes.Kind -> F
	shl = |k| |m| m.a.map(|x| Lanes.wrap(k, Lanes.pattern(k, x) * Lanes.pow2(masked(k, m.count))))

	## Right shift filling with copies of the sign bit (signed lanes) or
	## zeros (unsigned lanes).
	shr : Lanes.Kind -> F
	shr = |k| |m| m.a.map(|x| Lanes.floor_shr(x, masked(k, m.count)))

	## Right shift filling with zeros.
	shr_zf : Lanes.Kind -> F
	shr_zf = |k| |m| m.a.map(|x| Lanes.wrap(k, Lanes.pattern(k, x) // Lanes.pow2(masked(k, m.count))))

	## A shift whose count is not reduced: a count of at least the width
	## shifts every bit out, leaving zeros or, for an arithmetic shift of a
	## negative lane, all ones.
	unmasked : Lanes.Kind, F, Bool -> F
	unmasked = |k, f, sign_fill| |m| {
		if m.count.to_u64() >= k.bits {
			m.a.map(|x| if (sign_fill and x < 0) -1 else 0)
		} else {
			f(m)
		}
	}

	## A shift whose count is reduced modulo twice the width.
	double_mask : Lanes.Kind, F, Bool -> F
	double_mask = |k, f, sign_fill| |m| {
		c = m.count.to_u64() % (2 * k.bits)
		if c >= k.bits {
			m.a.map(|x| if (sign_fill and x < 0) -1 else 0)
		} else {
			f({ ..m, count: c.to_u8_wrap() })
		}
	}

	## `(a + 2^(count - 1)) >> count`, exactly; counts of `bits` or more give 0.
	shift_right_rounded : Lanes.Kind -> F
	shift_right_rounded = |k| |m| {
		c = m.count.to_u64()
		m.a.map(|x| if (c == 0) x else if (c >= k.bits) 0 else Lanes.floor_shr(x + Lanes.pow2(c - 1), c))
	}

	## A rounding shift whose bias add wraps at the lane width.
	shift_right_rounded_wrapped : Lanes.Kind -> F
	shift_right_rounded_wrapped = |k| |m| {
		c = m.count.to_u64()
		m.a.map(|x| if (c == 0) x else if (c >= k.bits) 0 else Lanes.floor_shr(Lanes.wrap(k, x + Lanes.pow2(c - 1)), c))
	}

	## A rounding shift whose count is taken modulo the lane width.
	shift_right_rounded_masked : Lanes.Kind -> F
	shift_right_rounded_masked = |k| |m| shift_right_rounded(k)({ ..m, count: (m.count.to_u64() % k.bits).to_u8_wrap() })

	## ---- Lane access and shuffles ----

	get_lane : Lanes.Kind -> F
	get_lane = |_| |m| [m.a.get(m.index) ?? 0]

	with_lane : Lanes.Kind -> F
	with_lane = |_| |m| m.a.set(m.index, m.value) ?? m.a

	broadcast_lane : Lanes.Kind -> F
	broadcast_lane = |_| |m| List.repeat(m.a.get(m.index) ?? 0, m.a.len())

	## Lane access with the index counted from the other end.
	mirrored_index : F -> F
	mirrored_index = |f| |m| f({ ..m, index: m.a.len() - 1 - m.index })

	## Lane access one lane further along, wrapping at the end.
	next_index : F -> F
	next_index = |f| |m| f({ ..m, index: (m.index + 1) % m.a.len() })

	interleave_lo : Lanes.Kind -> F
	interleave_lo = |_| |m| Lanes.interleave(Lanes.low_half(m.a), Lanes.low_half(m.b))

	interleave_hi : Lanes.Kind -> F
	interleave_hi = |_| |m| Lanes.interleave(Lanes.high_half(m.a), Lanes.high_half(m.b))

	even_lanes : Lanes.Kind -> F
	even_lanes = |_| |m| Lanes.every_other(m.a, 0).concat(Lanes.every_other(m.b, 0))

	odd_lanes : Lanes.Kind -> F
	odd_lanes = |_| |m| Lanes.every_other(m.a, 1).concat(Lanes.every_other(m.b, 1))

	reverse_lanes : Lanes.Kind -> F
	reverse_lanes = |_| |m| m.a.rev()

	## Reversal at byte granularity instead of lane granularity.
	reverse_bytes : Lanes.Kind -> F
	reverse_bytes = |k| |m| Lanes.reinterpret(Lanes.u8, k, Lanes.reinterpret(k, Lanes.u8, m.a).rev())

	## Bytes `count..count + 16` of `a ++ b`, for `count <= 16`.
	concat_shift_bytes : Lanes.Kind -> F
	concat_shift_bytes = |_| |m| m.a.concat(m.b).sublist({ start: m.count.to_u64() % 17, len: 16 })

	## Each lane of `b` indexes `a`, or gives 0 from 16 up.
	table_lookup : Lanes.Kind -> F
	table_lookup = |_| |m| m.b.map(|i| if (i >= 0 and i < 16) m.a.get(i.to_u64_wrap()) ?? 0 else 0)

	## `pshufb` without its fixup: indices below 128 wrap modulo 16.
	table_lookup_pshufb : Lanes.Kind -> F
	table_lookup_pshufb = |_| |m| m.b.map(|i| if (i < 128) m.a.get((i % 16).to_u64_wrap()) ?? 0 else 0)

	## ---- Widening, narrowing, reductions ----

	## Lanes extended to the output format exactly: `half` 0 is the low half.
	widen : U64 -> F
	widen = |half| |m| if (half == 0) Lanes.low_half(m.a) else Lanes.high_half(m.a)

	pairwise_plus : Lanes.Kind -> F
	pairwise_plus = |_| |m| Lanes.pairwise(m.a, |x, y| x + y)

	times_wide : U64 -> F
	times_wide = |half| |m| {
		pick = |lanes| if (half == 0) Lanes.low_half(lanes) else Lanes.high_half(lanes)
		Lanes.lanewise(pick(m.a), pick(m.b), |x, y| x * y)
	}

	## Adjacent products of `a` and `b` summed, then saturated or wrapped to
	## `out`.
	dot_pairs : Lanes.Kind, Bool -> F
	dot_pairs = |out, saturate| |m| Lanes.pairwise(Lanes.lanewise(m.a, m.b, |x, y| x * y), |p, q| if (saturate) Lanes.clamp(out, p + q) else Lanes.wrap(out, p + q))

	## The sum of `|a_i - b_i|` over each half.
	sums_of_abs_diffs : Lanes.Kind -> F
	sums_of_abs_diffs = |_| |m| {
		diffs = Lanes.lanewise(m.a, m.b, |x, y| if (x > y) x - y else y - x)
		[Lanes.sum(Lanes.low_half(diffs)), Lanes.sum(Lanes.high_half(diffs))]
	}

	sum : Lanes.Kind -> F
	sum = |_| |m| [Lanes.sum(m.a)]

	## A sum accumulated in `acc` lanes, wrapping as it goes.
	sum_in : Lanes.Kind -> F
	sum_in = |acc| |m| [m.a.fold(0, |s, x| Lanes.wrap(acc, s + x))]

	## Each lane of `a` then each lane of `b`, reduced to `out` by `f`.
	narrow : (I128 -> I128) -> F
	narrow = |f| |m| m.a.concat(m.b).map(f)

	## Lane 0 (`half` 0) or lane 1 of each input, multiplied without carries.
	carryless : U64 -> F
	carryless = |half| |m| {
		product = Lanes.carryless(m.a.get(half) ?? 0, m.b.get(half) ?? 0)
		Lanes.unpack(Lanes.u64, product)
	}

	## An ordinary product where the carryless one belongs.
	carrying : U64 -> F
	carrying = |half| |m| {
		x = Lanes.pattern(Lanes.u64, m.a.get(half) ?? 0).to_u128_wrap()
		y = Lanes.pattern(Lanes.u64, m.b.get(half) ?? 0).to_u128_wrap()
		Lanes.unpack(Lanes.u64, x * y)
	}

	## The same 128 bits as lanes of another format.
	bits_as : Lanes.Kind, Lanes.Kind -> F
	bits_as = |from, to| |m| Lanes.reinterpret(from, to, m.a)

	## Bits reinterpreted with the bytes of each lane, of whichever format
	## is wider, in big-endian order.
	bits_big_endian : Lanes.Kind, Lanes.Kind -> F
	bits_big_endian = |from, to| |m| {
		bytes = Lanes.reinterpret(from, Lanes.u8, m.a)
		width = if (from.bits > to.bits) from.bits else to.bits
		swapped = List.join(bytes.chunks_of(width // 8).map(|lane| lane.rev()))
		Lanes.reinterpret(Lanes.u8, to, swapped)
	}

	## Each lane converted by value, clamped to the new format, where its
	## bits belong.
	converted : Lanes.Kind -> F
	converted = |to| |m| m.a.map(|x| Lanes.clamp(to, x))

	## The lanes of each half reversed, but the halves left in place.
	reverse_within_halves : Lanes.Kind -> F
	reverse_within_halves = |_| |m| Lanes.low_half(m.a).rev().concat(Lanes.high_half(m.a).rev())
}
