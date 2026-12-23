app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import Lanes
import Ref
import VecCheck

## Every pure operation of `I16x8`, checked lane by lane against the exact
## integer models of `Ref`: construction and observation, bit
## reinterpretation as every other vector type, wrapping and saturating
## arithmetic, `negate_wrap` and `abs_wrap` at -32768, the low and high
## halves of products, the Q15 multiply at `(-32768, -32768)`, `dot_pairs`
## where all four lanes are -32768, bitwise operations, signed comparison
## masks and their bitmask and any/all tests, shifts by every count and the
## rounding shift past the lane width, saturating narrowing to `I8x16` and
## `U8x16`, lane access, shuffles, widening, pairwise sums, widening
## products and `sum_lanes`.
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
k = Lanes.i16

v : Lanes.Kind -> VecCheck.Out
v = |kind| Vector(kind)

s : Lanes.Kind -> VecCheck.Out
s = |kind| Scalar(kind)

d : Str, Ref.F -> VecCheck.Defect
d = |name, model| { name, model }

bool : Bool -> U128
bool = |b| if (b) 1 else 0

codec : VecCheck.Codec(I16x8, I16)
codec = {
	name: "I16x8",
	kind: k,
	to_lane: |x| x.to_i16_wrap(),
	of_lane: |x| x.to_i128(),
	from_list: I16x8.from_list,
	to_list: I16x8.to_list,
	splat: I16x8.splat,
	default: I16x8.default,
	with_lane: I16x8.with_lane,
	get_lane: I16x8.get_lane,
	to_bits: I16x8.to_u128_bits,
	from_bits: I16x8.from_u128_bits,
	inspect: |x| Str.inspect(x),
	to_inspect: |x| x.to_inspect(),
}

entries : List(VecCheck.Entry(I16x8))
entries = [
	{ name: "is_eq", run: |x| bool(x.a.is_eq(x.b)), out: s(Lanes.u8), model: Ref.is_eq(k), defects: [d("low-half", Ref.is_eq_low_half(k))] },
	{ name: "to_u128_bits", run: |x| x.a.to_u128_bits(), out: v(Lanes.u64), model: Ref.bits_as(k, Lanes.u64), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u64))] },
	{ name: "to_u8x16_bits", run: |x| x.a.to_u8x16_bits().to_u128_bits(), out: v(Lanes.u8), model: Ref.bits_as(k, Lanes.u8), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u8))] },
	{ name: "to_i8x16_bits", run: |x| x.a.to_i8x16_bits().to_u128_bits(), out: v(Lanes.i8), model: Ref.bits_as(k, Lanes.i8), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i8))] },
	{ name: "to_u16x8_bits", run: |x| x.a.to_u16x8_bits().to_u128_bits(), out: v(Lanes.u16), model: Ref.bits_as(k, Lanes.u16), defects: [d("converted", Ref.converted(Lanes.u16))] },
	{ name: "to_u32x4_bits", run: |x| x.a.to_u32x4_bits().to_u128_bits(), out: v(Lanes.u32), model: Ref.bits_as(k, Lanes.u32), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u32))] },
	{ name: "to_i32x4_bits", run: |x| x.a.to_i32x4_bits().to_u128_bits(), out: v(Lanes.i32), model: Ref.bits_as(k, Lanes.i32), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i32))] },
	{ name: "to_u64x2_bits", run: |x| x.a.to_u64x2_bits().to_u128_bits(), out: v(Lanes.u64), model: Ref.bits_as(k, Lanes.u64), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u64))] },
	{ name: "to_i64x2_bits", run: |x| x.a.to_i64x2_bits().to_u128_bits(), out: v(Lanes.i64), model: Ref.bits_as(k, Lanes.i64), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i64))] },
	{ name: "plus_wrap", run: |x| x.a.plus_wrap(x.b).to_u128_bits(), out: v(k), model: Ref.plus_wrap(k), defects: [d("saturated", Ref.plus_saturated(k)), d("width", Ref.other_width(k, Ref.plus_wrap))] },
	{ name: "minus_wrap", run: |x| x.a.minus_wrap(x.b).to_u128_bits(), out: v(k), model: Ref.minus_wrap(k), defects: [d("saturated", Ref.minus_saturated(k)), d("swapped", Ref.swap(Ref.minus_wrap(k))), d("width", Ref.other_width(k, Ref.minus_wrap))] },
	{ name: "plus_saturated", run: |x| x.a.plus_saturated(x.b).to_u128_bits(), out: v(k), model: Ref.plus_saturated(k), defects: [d("wrapped", Ref.plus_wrap(k)), d("unsigned", Ref.other_sign(k, Ref.plus_saturated))] },
	{ name: "minus_saturated", run: |x| x.a.minus_saturated(x.b).to_u128_bits(), out: v(k), model: Ref.minus_saturated(k), defects: [d("wrapped", Ref.minus_wrap(k)), d("unsigned", Ref.other_sign(k, Ref.minus_saturated)), d("swapped", Ref.swap(Ref.minus_saturated(k)))] },
	{ name: "negate_wrap", run: |x| x.a.negate_wrap().to_u128_bits(), out: v(k), model: Ref.negate_wrap(k), defects: [d("saturated", Ref.negate_saturated(k)), d("not", Ref.bitwise_not(k))] },
	{ name: "abs_wrap", run: |x| x.a.abs_wrap().to_u128_bits(), out: v(k), model: Ref.abs_wrap(k), defects: [d("saturated", Ref.abs_saturated(k)), d("negated", Ref.negate_wrap(k))] },
	{ name: "min", run: |x| x.a.min(x.b).to_u128_bits(), out: v(k), model: Ref.min(k), defects: [d("max", Ref.max(k)), d("unsigned", Ref.other_sign(k, Ref.min))] },
	{ name: "max", run: |x| x.a.max(x.b).to_u128_bits(), out: v(k), model: Ref.max(k), defects: [d("min", Ref.min(k)), d("unsigned", Ref.other_sign(k, Ref.max))] },
	{ name: "times_wrap", run: |x| x.a.times_wrap(x.b).to_u128_bits(), out: v(k), model: Ref.times_wrap(k), defects: [d("high", Ref.times_high(k)), d("width", Ref.other_width(k, Ref.times_wrap))] },
	{ name: "times_high", run: |x| x.a.times_high(x.b).to_u128_bits(), out: v(k), model: Ref.times_high(k), defects: [d("low", Ref.times_wrap(k)), d("unsigned", Ref.other_sign(k, Ref.times_high))] },
	{ name: "times_fixed_q15_saturated", run: |x| x.a.times_fixed_q15_saturated(x.b).to_u128_bits(), out: v(k), model: Ref.q15(k), defects: [d("truncated", Ref.q15_truncated(k)), d("wrapped", Ref.q15_wrapped(k))] },
	{ name: "dot_pairs", run: |x| x.a.dot_pairs(x.b).to_u128_bits(), out: v(Lanes.i32), model: Ref.dot_pairs(Lanes.i32, Bool.False), defects: [d("saturated", Ref.dot_pairs(Lanes.i32, Bool.True)), d("unsigned", |m| Ref.dot_pairs(Lanes.i32, Bool.False)({ ..m, a: m.a.map(|x| Lanes.pattern(k, x)), b: m.b.map(|x| Lanes.pattern(k, x)) })), d("short", Ref.short_a(Ref.dot_pairs(Lanes.i32, Bool.False)))] },
	{ name: "bitwise_and", run: |x| x.a.bitwise_and(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_and(k), defects: [d("or", Ref.bitwise_or(k)), d("xor", Ref.bitwise_xor(k))] },
	{ name: "bitwise_or", run: |x| x.a.bitwise_or(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_or(k), defects: [d("and", Ref.bitwise_and(k)), d("xor", Ref.bitwise_xor(k))] },
	{ name: "bitwise_xor", run: |x| x.a.bitwise_xor(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_xor(k), defects: [d("or", Ref.bitwise_or(k)), d("and", Ref.bitwise_and(k))] },
	{ name: "bitwise_not", run: |x| x.a.bitwise_not().to_u128_bits(), out: v(k), model: Ref.bitwise_not(k), defects: [d("negated", Ref.negate_wrap(k))] },
	{ name: "bit_select", run: |x| x.a.bit_select(x.b, x.c).to_u128_bits(), out: v(k), model: Ref.bit_select(k), defects: [d("arms-swapped", |m| Ref.bit_select(k)({ ..m, b: m.c, c: m.b })), d("unmasked-clear", |m| Ref.bitwise_or(k)({ ..m, a: Ref.bitwise_and(k)(m), b: m.c }))] },
	{ name: "eq_lanes", run: |x| x.a.eq_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.eq_lanes(k), defects: [d("inverted", Ref.inverted(k, Ref.eq_lanes(k))), d("gte", Ref.gte_lanes(k))] },
	{ name: "gt_lanes", run: |x| x.a.gt_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.gt_lanes(k), defects: [d("gte", Ref.gte_lanes(k)), d("swapped", Ref.lt_lanes(k)), d("unsigned", Ref.other_sign(k, Ref.gt_lanes)), d("inverted", Ref.inverted(k, Ref.gt_lanes(k)))] },
	{ name: "lt_lanes", run: |x| x.a.lt_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.lt_lanes(k), defects: [d("lte", Ref.lte_lanes(k)), d("swapped", Ref.gt_lanes(k)), d("unsigned", Ref.other_sign(k, Ref.lt_lanes)), d("inverted", Ref.inverted(k, Ref.lt_lanes(k)))] },
	{ name: "gte_lanes", run: |x| x.a.gte_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.gte_lanes(k), defects: [d("gt", Ref.gt_lanes(k)), d("unsigned", Ref.other_sign(k, Ref.gte_lanes)), d("inverted", Ref.inverted(k, Ref.gte_lanes(k)))] },
	{ name: "lte_lanes", run: |x| x.a.lte_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.lte_lanes(k), defects: [d("lt", Ref.lt_lanes(k)), d("unsigned", Ref.other_sign(k, Ref.lte_lanes)), d("inverted", Ref.inverted(k, Ref.lte_lanes(k)))] },
	{ name: "to_bitmask", run: |x| x.a.to_bitmask().to_u128(), out: s(Lanes.u8), model: Ref.bitmask(k), defects: [d("reversed", Ref.bitmask_reversed(k)), d("low-bit", Ref.bitmask_low_bit(k)), d("short", Ref.short_a(Ref.bitmask(k)))] },
	{ name: "any_lanes_set", run: |x| bool(x.a.any_lanes_set()), out: s(Lanes.u8), model: Ref.any_lanes_set(k), defects: [d("all", Ref.all_lanes_set(k)), d("low-bit", Ref.any_low_bit(k)), d("short", Ref.short_a(Ref.any_lanes_set(k)))] },
	{ name: "all_lanes_set", run: |x| bool(x.a.all_lanes_set()), out: s(Lanes.u8), model: Ref.all_lanes_set(k), defects: [d("any", Ref.any_lanes_set(k)), d("low-bit", Ref.all_low_bit(k)), d("short", |m| Ref.all_lanes_set(k)({ ..m, a: m.a.drop_last(1) }))] },
	{ name: "shl_wrap", run: |x| x.a.shl_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shl(k), defects: [d("unmasked", Ref.unmasked(k, Ref.shl(k), Bool.False)), d("double-mask", Ref.double_mask(k, Ref.shl(k), Bool.False)), d("width", Ref.other_width(k, Ref.shl))] },
	{ name: "shr_wrap", run: |x| x.a.shr_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shr(k), defects: [d("logical", Ref.shr_zf(k)), d("unmasked", Ref.unmasked(k, Ref.shr(k), Bool.True)), d("double-mask", Ref.double_mask(k, Ref.shr(k), Bool.True)), d("width", Ref.other_width(k, Ref.shr))] },
	{ name: "shr_zf_wrap", run: |x| x.a.shr_zf_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shr_zf(k), defects: [d("arithmetic", Ref.shr(k)), d("unmasked", Ref.unmasked(k, Ref.shr_zf(k), Bool.False)), d("width", Ref.other_width(k, Ref.shr_zf))] },
	{ name: "shift_right_rounded_by", run: |x| x.a.shift_right_rounded_by(x.count).to_u128_bits(), out: v(k), model: Ref.shift_right_rounded(k), defects: [d("truncated", Ref.unmasked(k, Ref.shr(k), Bool.False)), d("wrapped-bias", Ref.shift_right_rounded_wrapped(k)), d("masked-count", Ref.shift_right_rounded_masked(k))] },
	{ name: "get_lane", run: |x| x.a.get_lane(x.index).to_i128().to_u128_wrap(), out: s(k), model: Ref.get_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.get_lane(k))), d("next", Ref.next_index(Ref.get_lane(k)))] },
	{ name: "with_lane", run: |x| x.a.with_lane(x.index, x.value.to_i16_wrap()).to_u128_bits(), out: v(k), model: Ref.with_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.with_lane(k))), d("next", Ref.next_index(Ref.with_lane(k)))] },
	{ name: "broadcast_lane", run: |x| x.a.broadcast_lane(x.index).to_u128_bits(), out: v(k), model: Ref.broadcast_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.broadcast_lane(k))), d("next", Ref.next_index(Ref.broadcast_lane(k)))] },
	{ name: "interleave_lo", run: |x| x.a.interleave_lo(x.b).to_u128_bits(), out: v(k), model: Ref.interleave_lo(k), defects: [d("hi", Ref.interleave_hi(k)), d("swapped", Ref.swap(Ref.interleave_lo(k)))] },
	{ name: "interleave_hi", run: |x| x.a.interleave_hi(x.b).to_u128_bits(), out: v(k), model: Ref.interleave_hi(k), defects: [d("lo", Ref.interleave_lo(k)), d("swapped", Ref.swap(Ref.interleave_hi(k)))] },
	{ name: "even_lanes", run: |x| x.a.even_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.even_lanes(k), defects: [d("odd", Ref.odd_lanes(k)), d("swapped", Ref.swap(Ref.even_lanes(k)))] },
	{ name: "odd_lanes", run: |x| x.a.odd_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.odd_lanes(k), defects: [d("even", Ref.even_lanes(k)), d("swapped", Ref.swap(Ref.odd_lanes(k)))] },
	{ name: "reverse_lanes", run: |x| x.a.reverse_lanes().to_u128_bits(), out: v(k), model: Ref.reverse_lanes(k), defects: [d("within-halves", Ref.reverse_within_halves(k)), d("bytes", Ref.reverse_bytes(k))] },
	{ name: "to_i32x4_lo", run: |x| x.a.to_i32x4_lo().to_u128_bits(), out: v(Lanes.i32), model: Ref.widen(0), defects: [d("hi", Ref.widen(1)), d("zero-extended", |m| Ref.widen(0)(m).map(|x| Lanes.wrap(Lanes.i32, Lanes.wrap(Lanes.u16, x))))] },
	{ name: "to_i32x4_hi", run: |x| x.a.to_i32x4_hi().to_u128_bits(), out: v(Lanes.i32), model: Ref.widen(1), defects: [d("lo", Ref.widen(0)), d("zero-extended", |m| Ref.widen(1)(m).map(|x| Lanes.wrap(Lanes.i32, Lanes.wrap(Lanes.u16, x))))] },
	{ name: "pairwise_plus_to_i32x4", run: |x| x.a.pairwise_plus_to_i32x4().to_u128_bits(), out: v(Lanes.i32), model: Ref.pairwise_plus(k), defects: [d("wrapped", |m| Lanes.pairwise(m.a, |p, q| Lanes.wrap(k, p + q))), d("unsigned", |m| Lanes.pairwise(m.a, |p, q| Lanes.wrap(Lanes.i32, Lanes.wrap(Lanes.u16, p) + Lanes.wrap(Lanes.u16, q))))] },
	{ name: "times_wide_lo", run: |x| x.a.times_wide_lo(x.b).to_u128_bits(), out: v(Lanes.i32), model: Ref.times_wide(0), defects: [d("hi", Ref.times_wide(1)), d("wrapped", |m| Ref.times_wide(0)(m).map(|p| Lanes.wrap(k, p))), d("unsigned", |m| Ref.times_wide(0)({ ..m, a: Lanes.reinterpret(k, Lanes.u16, m.a), b: Lanes.reinterpret(k, Lanes.u16, m.b) }).map(|p| Lanes.wrap(Lanes.i32, p)))] },
	{ name: "times_wide_hi", run: |x| x.a.times_wide_hi(x.b).to_u128_bits(), out: v(Lanes.i32), model: Ref.times_wide(1), defects: [d("lo", Ref.times_wide(0)), d("wrapped", |m| Ref.times_wide(1)(m).map(|p| Lanes.wrap(k, p))), d("unsigned", |m| Ref.times_wide(1)({ ..m, a: Lanes.reinterpret(k, Lanes.u16, m.a), b: Lanes.reinterpret(k, Lanes.u16, m.b) }).map(|p| Lanes.wrap(Lanes.i32, p)))] },
	{ name: "narrow_to_i8x16_saturated", run: |x| x.a.narrow_to_i8x16_saturated(x.b).to_u128_bits(), out: v(Lanes.i8), model: Ref.narrow(|x| Lanes.clamp(Lanes.i8, x)), defects: [d("wrapped", Ref.narrow(|x| Lanes.wrap(Lanes.i8, x))), d("unsigned-result", Ref.narrow(|x| Lanes.wrap(Lanes.i8, Lanes.clamp(Lanes.flip(Lanes.i8), x)))), d("swapped", Ref.swap(Ref.narrow(|x| Lanes.clamp(Lanes.i8, x))))] },
	{ name: "narrow_to_u8x16_saturated", run: |x| x.a.narrow_to_u8x16_saturated(x.b).to_u128_bits(), out: v(Lanes.u8), model: Ref.narrow(|x| Lanes.clamp(Lanes.u8, x)), defects: [d("wrapped", Ref.narrow(|x| Lanes.wrap(Lanes.u8, x))), d("unsigned-source", Ref.narrow(|x| Lanes.clamp(Lanes.u8, Lanes.pattern(k, x)))), d("swapped", Ref.swap(Ref.narrow(|x| Lanes.clamp(Lanes.u8, x))))] },
	{ name: "sum_lanes", run: |x| x.a.sum_lanes().to_i128().to_u128_wrap(), out: s(Lanes.i32), model: Ref.sum(k), defects: [d("wrapped", Ref.sum_in(k)), d("short", Ref.short_a(Ref.sum(k))), d("unsigned", |m| [Lanes.wrap(Lanes.i32, Lanes.sum(Lanes.reinterpret(k, Lanes.u16, m.a)))])] },
]

q15_min_case : Fuzz.Example(VecCheck.Case)
q15_min_case = Fuzz.example({
	name: "times_fixed_q15_saturated (-32768, -32768) -> 32767",
	revision: "1",
	make: || {
		min_lanes = List.repeat({ kind: 3, raw: 0 }, 8)
		{
			a: min_lanes,
			b: min_lanes,
			c: min_lanes,
			count: { kind: 0, raw: 0 },
			index: 0,
			value: { kind: 3, raw: 0 },
			route: 0,
		}
	},
})

run_i16x8! : VecCheck.Case => Fuzz.Outcome
run_i16x8! = |case| {
	outcome = VecCheck.run!(codec, entries, case)
	if case.a.len() <= 16 and case.b.len() <= 16 and case.c.len() <= 16 {
		model = VecCheck.model_of(k, case)
		if Lanes.lanewise(model.a, model.b, |x, y| if (x == -32768 and y == -32768) 1 else 0).any(|flag| flag == 1) {
			va = VecCheck.build(codec, case.route, model.a)
			vb = VecCheck.build(codec, case.route + 1, model.b)
			q15_out = va.times_fixed_q15_saturated(vb).to_list()
			for lane_idx in 0.U64..<8 {
				if model.a.get(lane_idx) == Ok(-32768) and model.b.get(lane_idx) == Ok(-32768) {
					if q15_out.get(lane_idx) != Ok(32767) {
						crash "I16x8.times_fixed_q15_saturated(-32768, -32768) did not saturate to 32767"
					}
					Star.mark!("pinned q15 (-32768, -32768) -> 32767")
				}
			}
		}
	}
	outcome
}

property = Fuzz.target_with!({
	name: "simdI16x8",
	examples: VecCheck.examples(k, 64).append(q15_min_case),
	generator: VecCheck.generator,
	test!: run_i16x8!,
	show: Str.inspect,
}).with_goals(
	VecCheck.goals(entries).concat(VecCheck.common_goals).append("pinned q15 (-32768, -32768) -> 32767"),
)

target = Star.suite([property])
