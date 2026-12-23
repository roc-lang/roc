app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import Lanes
import Ref
import VecCheck

## Every pure operation of `U8x16`, checked lane by lane against the exact
## integer models of `Ref`: construction and observation, bit
## reinterpretation as every other vector type, wrapping and saturating
## arithmetic, `abs_diff` and `avg_rounded`, bitwise operations, comparison
## masks and their bitmask and any/all tests, shifts by every count, lane
## access, shuffles, the dynamic `table_lookup` and the `concat_shift_bytes`
## window (whose count crash past 16 is likewise kept out of range),
## widening, pairwise sums and products, `dot_pairs_saturated`,
## `sums_of_abs_diffs` and `sum_lanes`.
##
## Each input builds three vectors from composed boundary lanes by one of
## four construction routes, and every route must agree. Every operation runs
## inside its own measurement and must not touch the heap. Each entry names
## realistic defects (the other signedness, the wrong lane width, wrapping
## for saturating, an unmasked count, a skipped last lane, swapped operands,
## an inverted mask, ...) and the examples must separate each from the real
## result. `load`, `store` and `append_to` take lists and are checked by
## `simdStore`. The lane-index crash of `get_lane`, `with_lane` and
## `broadcast_lane` ends the process, so inputs keep indices in range.
k : Lanes.Kind
k = Lanes.u8

v : Lanes.Kind -> VecCheck.Out
v = |kind| Vector(kind)

s : Lanes.Kind -> VecCheck.Out
s = |kind| Scalar(kind)

d : Str, Ref.F -> VecCheck.Defect
d = |name, model| { name, model }

bool : Bool -> U128
bool = |b| if (b) 1 else 0

codec : VecCheck.Codec(U8x16, U8)
codec = {
	name: "U8x16",
	kind: k,
	to_lane: |x| x.to_u8_wrap(),
	of_lane: |x| x.to_i128(),
	from_list: U8x16.from_list,
	to_list: U8x16.to_list,
	splat: U8x16.splat,
	default: U8x16.default,
	with_lane: U8x16.with_lane,
	get_lane: U8x16.get_lane,
	to_bits: U8x16.to_u128_bits,
	from_bits: U8x16.from_u128_bits,
	inspect: |x| Str.inspect(x),
	to_inspect: |x| x.to_inspect(),
}

## `b` read as signed bytes, for the mixed-signedness dot product.
signed_b : Ref.F -> Ref.F
signed_b = |f| |m| f({ ..m, b: Lanes.reinterpret(k, Lanes.i8, m.b) })

## Sums of the lower and upper eight lanes.
halves : List(I128) -> List(I128)
halves = |lanes| [Lanes.sum(Lanes.low_half(lanes)), Lanes.sum(Lanes.high_half(lanes))]

entries : List(VecCheck.Entry(U8x16))
entries = [
	{ name: "is_eq", run: |x| bool(x.a.is_eq(x.b)), out: s(Lanes.u8), model: Ref.is_eq(k), defects: [d("low-half", Ref.is_eq_low_half(k))] },
	{ name: "to_u128_bits", run: |x| x.a.to_u128_bits(), out: v(Lanes.u64), model: Ref.bits_as(k, Lanes.u64), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u64))] },
	{ name: "to_i8x16_bits", run: |x| x.a.to_i8x16_bits().to_u128_bits(), out: v(Lanes.i8), model: Ref.bits_as(k, Lanes.i8), defects: [d("converted", Ref.converted(Lanes.i8))] },
	{ name: "to_u16x8_bits", run: |x| x.a.to_u16x8_bits().to_u128_bits(), out: v(Lanes.u16), model: Ref.bits_as(k, Lanes.u16), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u16))] },
	{ name: "to_i16x8_bits", run: |x| x.a.to_i16x8_bits().to_u128_bits(), out: v(Lanes.i16), model: Ref.bits_as(k, Lanes.i16), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i16))] },
	{ name: "to_u32x4_bits", run: |x| x.a.to_u32x4_bits().to_u128_bits(), out: v(Lanes.u32), model: Ref.bits_as(k, Lanes.u32), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u32))] },
	{ name: "to_i32x4_bits", run: |x| x.a.to_i32x4_bits().to_u128_bits(), out: v(Lanes.i32), model: Ref.bits_as(k, Lanes.i32), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i32))] },
	{ name: "to_u64x2_bits", run: |x| x.a.to_u64x2_bits().to_u128_bits(), out: v(Lanes.u64), model: Ref.bits_as(k, Lanes.u64), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u64))] },
	{ name: "to_i64x2_bits", run: |x| x.a.to_i64x2_bits().to_u128_bits(), out: v(Lanes.i64), model: Ref.bits_as(k, Lanes.i64), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i64))] },
	{ name: "plus_wrap", run: |x| x.a.plus_wrap(x.b).to_u128_bits(), out: v(k), model: Ref.plus_wrap(k), defects: [d("saturated", Ref.plus_saturated(k)), d("width", Ref.other_width(k, Ref.plus_wrap))] },
	{ name: "minus_wrap", run: |x| x.a.minus_wrap(x.b).to_u128_bits(), out: v(k), model: Ref.minus_wrap(k), defects: [d("saturated", Ref.minus_saturated(k)), d("swapped", Ref.swap(Ref.minus_wrap(k))), d("width", Ref.other_width(k, Ref.minus_wrap))] },
	{ name: "plus_saturated", run: |x| x.a.plus_saturated(x.b).to_u128_bits(), out: v(k), model: Ref.plus_saturated(k), defects: [d("wrapped", Ref.plus_wrap(k)), d("signed", Ref.other_sign(k, Ref.plus_saturated))] },
	{ name: "minus_saturated", run: |x| x.a.minus_saturated(x.b).to_u128_bits(), out: v(k), model: Ref.minus_saturated(k), defects: [d("wrapped", Ref.minus_wrap(k)), d("signed", Ref.other_sign(k, Ref.minus_saturated)), d("swapped", Ref.swap(Ref.minus_saturated(k)))] },
	{ name: "min", run: |x| x.a.min(x.b).to_u128_bits(), out: v(k), model: Ref.min(k), defects: [d("max", Ref.max(k)), d("signed", Ref.other_sign(k, Ref.min))] },
	{ name: "max", run: |x| x.a.max(x.b).to_u128_bits(), out: v(k), model: Ref.max(k), defects: [d("min", Ref.min(k)), d("signed", Ref.other_sign(k, Ref.max))] },
	{ name: "abs_diff", run: |x| x.a.abs_diff(x.b).to_u128_bits(), out: v(k), model: Ref.abs_diff(k), defects: [d("wrapped", Ref.minus_wrap(k)), d("signed", Ref.other_sign(k, Ref.abs_diff))] },
	{ name: "avg_rounded", run: |x| x.a.avg_rounded(x.b).to_u128_bits(), out: v(k), model: Ref.avg_rounded(k), defects: [d("truncated", Ref.avg_truncated(k)), d("wrapped", Ref.avg_wrapped(k))] },
	{ name: "bitwise_and", run: |x| x.a.bitwise_and(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_and(k), defects: [d("or", Ref.bitwise_or(k)), d("xor", Ref.bitwise_xor(k))] },
	{ name: "bitwise_or", run: |x| x.a.bitwise_or(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_or(k), defects: [d("and", Ref.bitwise_and(k)), d("xor", Ref.bitwise_xor(k))] },
	{ name: "bitwise_xor", run: |x| x.a.bitwise_xor(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_xor(k), defects: [d("or", Ref.bitwise_or(k)), d("and", Ref.bitwise_and(k))] },
	{ name: "bitwise_not", run: |x| x.a.bitwise_not().to_u128_bits(), out: v(k), model: Ref.bitwise_not(k), defects: [d("negated", Ref.negate_wrap(k))] },
	{ name: "bit_select", run: |x| x.a.bit_select(x.b, x.c).to_u128_bits(), out: v(k), model: Ref.bit_select(k), defects: [d("arms-swapped", |m| Ref.bit_select(k)({ ..m, b: m.c, c: m.b })), d("unmasked-clear", |m| Ref.bitwise_or(k)({ ..m, a: Ref.bitwise_and(k)(m), b: m.c }))] },
	{ name: "eq_lanes", run: |x| x.a.eq_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.eq_lanes(k), defects: [d("inverted", Ref.inverted(k, Ref.eq_lanes(k))), d("gte", Ref.gte_lanes(k))] },
	{ name: "gt_lanes", run: |x| x.a.gt_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.gt_lanes(k), defects: [d("gte", Ref.gte_lanes(k)), d("swapped", Ref.lt_lanes(k)), d("signed", Ref.other_sign(k, Ref.gt_lanes)), d("inverted", Ref.inverted(k, Ref.gt_lanes(k)))] },
	{ name: "lt_lanes", run: |x| x.a.lt_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.lt_lanes(k), defects: [d("lte", Ref.lte_lanes(k)), d("swapped", Ref.gt_lanes(k)), d("signed", Ref.other_sign(k, Ref.lt_lanes)), d("inverted", Ref.inverted(k, Ref.lt_lanes(k)))] },
	{ name: "gte_lanes", run: |x| x.a.gte_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.gte_lanes(k), defects: [d("gt", Ref.gt_lanes(k)), d("signed", Ref.other_sign(k, Ref.gte_lanes)), d("inverted", Ref.inverted(k, Ref.gte_lanes(k)))] },
	{ name: "lte_lanes", run: |x| x.a.lte_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.lte_lanes(k), defects: [d("lt", Ref.lt_lanes(k)), d("signed", Ref.other_sign(k, Ref.lte_lanes)), d("inverted", Ref.inverted(k, Ref.lte_lanes(k)))] },
	{ name: "to_bitmask", run: |x| x.a.to_bitmask().to_u128(), out: s(Lanes.u16), model: Ref.bitmask(k), defects: [d("reversed", Ref.bitmask_reversed(k)), d("low-bit", Ref.bitmask_low_bit(k)), d("short", Ref.short_a(Ref.bitmask(k)))] },
	{ name: "any_lanes_set", run: |x| bool(x.a.any_lanes_set()), out: s(Lanes.u8), model: Ref.any_lanes_set(k), defects: [d("all", Ref.all_lanes_set(k)), d("low-bit", Ref.any_low_bit(k)), d("short", Ref.short_a(Ref.any_lanes_set(k)))] },
	{ name: "all_lanes_set", run: |x| bool(x.a.all_lanes_set()), out: s(Lanes.u8), model: Ref.all_lanes_set(k), defects: [d("any", Ref.any_lanes_set(k)), d("low-bit", Ref.all_low_bit(k)), d("short", |m| Ref.all_lanes_set(k)({ ..m, a: m.a.drop_last(1) }))] },
	{ name: "shl_wrap", run: |x| x.a.shl_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shl(k), defects: [d("unmasked", Ref.unmasked(k, Ref.shl(k), Bool.False)), d("double-mask", Ref.double_mask(k, Ref.shl(k), Bool.False)), d("width", Ref.other_width(k, Ref.shl))] },
	{ name: "shr_wrap", run: |x| x.a.shr_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shr(k), defects: [d("arithmetic", Ref.other_sign(k, Ref.shr)), d("unmasked", Ref.unmasked(k, Ref.shr(k), Bool.False)), d("double-mask", Ref.double_mask(k, Ref.shr(k), Bool.False)), d("width", Ref.other_width(k, Ref.shr))] },
	{ name: "shr_zf_wrap", run: |x| x.a.shr_zf_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shr_zf(k), defects: [d("arithmetic", Ref.other_sign(k, Ref.shr)), d("unmasked", Ref.unmasked(k, Ref.shr_zf(k), Bool.False)), d("width", Ref.other_width(k, Ref.shr_zf))] },
	{ name: "get_lane", run: |x| x.a.get_lane(x.index).to_u128(), out: s(k), model: Ref.get_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.get_lane(k))), d("next", Ref.next_index(Ref.get_lane(k)))] },
	{ name: "with_lane", run: |x| x.a.with_lane(x.index, x.value.to_u8_wrap()).to_u128_bits(), out: v(k), model: Ref.with_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.with_lane(k))), d("next", Ref.next_index(Ref.with_lane(k)))] },
	{ name: "broadcast_lane", run: |x| x.a.broadcast_lane(x.index).to_u128_bits(), out: v(k), model: Ref.broadcast_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.broadcast_lane(k))), d("next", Ref.next_index(Ref.broadcast_lane(k)))] },
	{ name: "interleave_lo", run: |x| x.a.interleave_lo(x.b).to_u128_bits(), out: v(k), model: Ref.interleave_lo(k), defects: [d("hi", Ref.interleave_hi(k)), d("swapped", Ref.swap(Ref.interleave_lo(k)))] },
	{ name: "interleave_hi", run: |x| x.a.interleave_hi(x.b).to_u128_bits(), out: v(k), model: Ref.interleave_hi(k), defects: [d("lo", Ref.interleave_lo(k)), d("swapped", Ref.swap(Ref.interleave_hi(k)))] },
	{ name: "even_lanes", run: |x| x.a.even_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.even_lanes(k), defects: [d("odd", Ref.odd_lanes(k)), d("swapped", Ref.swap(Ref.even_lanes(k)))] },
	{ name: "odd_lanes", run: |x| x.a.odd_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.odd_lanes(k), defects: [d("even", Ref.even_lanes(k)), d("swapped", Ref.swap(Ref.odd_lanes(k)))] },
	{ name: "reverse_lanes", run: |x| x.a.reverse_lanes().to_u128_bits(), out: v(k), model: Ref.reverse_lanes(k), defects: [d("within-halves", Ref.reverse_within_halves(k))] },
	{ name: "concat_shift_bytes", run: |x| x.a.concat_shift_bytes(x.b, x.count % 17).to_u128_bits(), out: v(k), model: Ref.concat_shift_bytes(k), defects: [d("off-by-one", |m| Ref.concat_shift_bytes(k)({ ..m, count: (m.count % 17 + 1) % 17 })), d("swapped", Ref.swap(Ref.concat_shift_bytes(k)))] },
	{ name: "table_lookup", run: |x| x.a.table_lookup(x.b).to_u128_bits(), out: v(k), model: Ref.table_lookup(k), defects: [d("pshufb", Ref.table_lookup_pshufb(k)), d("wrapped-index", |m| m.b.map(|i| m.a.get((i % 16).to_u64_wrap()) ?? 0))] },
	{ name: "to_u16x8_lo", run: |x| x.a.to_u16x8_lo().to_u128_bits(), out: v(Lanes.u16), model: Ref.widen(0), defects: [d("hi", Ref.widen(1)), d("sign-extended", |m| Ref.widen(0)(m).map(|x| Lanes.wrap(Lanes.u16, Lanes.wrap(Lanes.i8, x))))] },
	{ name: "to_u16x8_hi", run: |x| x.a.to_u16x8_hi().to_u128_bits(), out: v(Lanes.u16), model: Ref.widen(1), defects: [d("lo", Ref.widen(0)), d("sign-extended", |m| Ref.widen(1)(m).map(|x| Lanes.wrap(Lanes.u16, Lanes.wrap(Lanes.i8, x))))] },
	{ name: "pairwise_plus_to_u16x8", run: |x| x.a.pairwise_plus_to_u16x8().to_u128_bits(), out: v(Lanes.u16), model: Ref.pairwise_plus(k), defects: [d("wrapped", |m| Lanes.pairwise(m.a, |p, q| Lanes.wrap(k, p + q))), d("signed", |m| Lanes.pairwise(m.a, |p, q| Lanes.wrap(Lanes.u16, Lanes.wrap(Lanes.i8, p) + Lanes.wrap(Lanes.i8, q))))] },
	{ name: "times_wide_lo", run: |x| x.a.times_wide_lo(x.b).to_u128_bits(), out: v(Lanes.u16), model: Ref.times_wide(0), defects: [d("hi", Ref.times_wide(1)), d("wrapped", |m| Ref.times_wide(0)(m).map(|p| Lanes.wrap(k, p))), d("signed", |m| Ref.times_wide(0)({ ..m, a: Lanes.reinterpret(k, Lanes.i8, m.a), b: Lanes.reinterpret(k, Lanes.i8, m.b) }).map(|p| Lanes.wrap(Lanes.u16, p)))] },
	{ name: "times_wide_hi", run: |x| x.a.times_wide_hi(x.b).to_u128_bits(), out: v(Lanes.u16), model: Ref.times_wide(1), defects: [d("lo", Ref.times_wide(0)), d("wrapped", |m| Ref.times_wide(1)(m).map(|p| Lanes.wrap(k, p))), d("signed", |m| Ref.times_wide(1)({ ..m, a: Lanes.reinterpret(k, Lanes.i8, m.a), b: Lanes.reinterpret(k, Lanes.i8, m.b) }).map(|p| Lanes.wrap(Lanes.u16, p)))] },
	{ name: "dot_pairs_saturated", run: |x| x.a.dot_pairs_saturated(x.b.to_i8x16_bits()).to_u128_bits(), out: v(Lanes.i16), model: signed_b(Ref.dot_pairs(Lanes.i16, Bool.True)), defects: [d("wrapped", signed_b(Ref.dot_pairs(Lanes.i16, Bool.False))), d("unsigned-b", Ref.dot_pairs(Lanes.i16, Bool.True)), d("signed-a", |m| signed_b(Ref.dot_pairs(Lanes.i16, Bool.True))({ ..m, a: Lanes.reinterpret(k, Lanes.i8, m.a) }))] },
	{ name: "sums_of_abs_diffs", run: |x| x.a.sums_of_abs_diffs(x.b).to_u128_bits(), out: v(Lanes.u64), model: Ref.sums_of_abs_diffs(k), defects: [d("wrapped", |m| halves(Ref.minus_wrap(k)(m))), d("short", Ref.short_a(Ref.sums_of_abs_diffs(k))), d("one-sum", |m| [Lanes.sum(Ref.abs_diff(k)(m)), 0])] },
	{ name: "sum_lanes", run: |x| x.a.sum_lanes().to_u128(), out: s(Lanes.u32), model: Ref.sum(k), defects: [d("wrapped", Ref.sum_in(k)), d("short", Ref.short_a(Ref.sum(k))), d("signed", |m| [Lanes.wrap(Lanes.u32, Lanes.sum(Lanes.reinterpret(k, Lanes.i8, m.a)))])] },
]

pinned_pieces : List(U8) -> List(Lanes.Piece)
pinned_pieces = |vals| vals.map(|val| { kind: 11, raw: val.to_u64() })

pinned_case : Str, List(U8), List(U8), Lanes.Piece -> Fuzz.Example(VecCheck.Case)
pinned_case = |name, a_vals, b_vals, count| Fuzz.example({
	name,
	revision: "1",
	make: || {
		a: pinned_pieces(a_vals),
		b: pinned_pieces(b_vals),
		c: pinned_pieces(a_vals),
		count,
		index: 0,
		value: { kind: 0, raw: 0 },
		route: 0,
	},
})

run_u8x16! : VecCheck.Case => Fuzz.Outcome
run_u8x16! = |case| {
	outcome = VecCheck.run!(codec, entries, case)
	if case.a.len() <= 16 and case.b.len() <= 16 and case.c.len() <= 16 {
		model = VecCheck.model_of(k, case)
		has_in_range = model.b.any(|idx| idx >= 0 and idx < 16 and (model.a.get(idx.to_u64_wrap()) ?? 0) != 0)
		has_oob_low = model.b.any(|idx| idx >= 16 and idx < 128)
		has_oob_high = model.b.any(|idx| idx >= 128)
		if has_in_range and has_oob_low and has_oob_high {
			Star.mark!("pinned table_lookup >= 16 -> 0")
		}
		shift_count = model.count % 17
		if model.a != model.b {
			if shift_count == 0 {
				Star.mark!("pinned concat_shift_bytes 0")
			} else if shift_count == 16 {
				Star.mark!("pinned concat_shift_bytes 16")
			}
		}
	}
	outcome
}

property = Fuzz.target_with!({
	name: "simdU8x16",
	examples: VecCheck.examples(k, 48).concat([
		pinned_case(
			"table_lookup index >= 16 -> 0",
			[1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16],
			[0, 15, 16, 17, 31, 32, 63, 64, 127, 128, 129, 200, 254, 255, 1, 16],
			{ kind: 0, raw: 0 },
		),
		pinned_case(
			"concat_shift_bytes count 0",
			[10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25],
			[100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 113, 114, 115],
			{ kind: 0, raw: 0 },
		),
		pinned_case(
			"concat_shift_bytes count 16",
			[10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25],
			[100, 101, 102, 103, 104, 105, 106, 107, 108, 109, 110, 111, 112, 113, 114, 115],
			{ kind: 7, raw: 16 },
		),
	]),
	generator: VecCheck.generator,
	test!: run_u8x16!,
	show: Str.inspect,
}).with_goals(
	VecCheck.goals(entries).concat(VecCheck.common_goals).concat([
		"pinned table_lookup >= 16 -> 0",
		"pinned concat_shift_bytes 0",
		"pinned concat_shift_bytes 16",
	]),
)

target = Star.suite([property])
