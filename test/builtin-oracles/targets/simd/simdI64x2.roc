app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import Lanes
import Ref
import VecCheck

## Every pure operation of `I64x2`, checked lane by lane against the exact
## integer models of `Ref`: construction and observation, bit
## reinterpretation as every other vector type, wrapping arithmetic and
## `negate_wrap` at the lowest lane, bitwise operations, signed 64-bit
## comparison masks and their bitmask and any/all tests, logical and
## arithmetic shifts by every count, lane access, interleaving and reversal,
## and `sum_lanes_wrap`.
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
k = Lanes.i64

v : Lanes.Kind -> VecCheck.Out
v = |kind| Vector(kind)

s : Lanes.Kind -> VecCheck.Out
s = |kind| Scalar(kind)

d : Str, Ref.F -> VecCheck.Defect
d = |name, model| { name, model }

bool : Bool -> U128
bool = |b| if (b) 1 else 0

codec : VecCheck.Codec(I64x2, I64)
codec = {
	name: "I64x2",
	kind: k,
	to_lane: |x| x.to_i64_wrap(),
	of_lane: |x| x.to_i128(),
	from_list: I64x2.from_list,
	to_list: I64x2.to_list,
	splat: I64x2.splat,
	default: I64x2.default,
	with_lane: I64x2.with_lane,
	get_lane: I64x2.get_lane,
	to_bits: I64x2.to_u128_bits,
	from_bits: I64x2.from_u128_bits,
	inspect: |x| Str.inspect(x),
	to_inspect: |x| x.to_inspect(),
}

entries : List(VecCheck.Entry(I64x2))
entries = [
	{ name: "is_eq", run: |x| bool(x.a.is_eq(x.b)), out: s(Lanes.u8), model: Ref.is_eq(k), defects: [d("low-half", Ref.is_eq_low_half(k))] },
	{ name: "to_u128_bits", run: |x| x.a.to_u128_bits(), out: v(Lanes.u64), model: Ref.bits_as(k, Lanes.u64), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u64))] },
	{ name: "to_u8x16_bits", run: |x| x.a.to_u8x16_bits().to_u128_bits(), out: v(Lanes.u8), model: Ref.bits_as(k, Lanes.u8), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u8))] },
	{ name: "to_i8x16_bits", run: |x| x.a.to_i8x16_bits().to_u128_bits(), out: v(Lanes.i8), model: Ref.bits_as(k, Lanes.i8), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i8))] },
	{ name: "to_u16x8_bits", run: |x| x.a.to_u16x8_bits().to_u128_bits(), out: v(Lanes.u16), model: Ref.bits_as(k, Lanes.u16), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u16))] },
	{ name: "to_i16x8_bits", run: |x| x.a.to_i16x8_bits().to_u128_bits(), out: v(Lanes.i16), model: Ref.bits_as(k, Lanes.i16), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i16))] },
	{ name: "to_u32x4_bits", run: |x| x.a.to_u32x4_bits().to_u128_bits(), out: v(Lanes.u32), model: Ref.bits_as(k, Lanes.u32), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.u32))] },
	{ name: "to_i32x4_bits", run: |x| x.a.to_i32x4_bits().to_u128_bits(), out: v(Lanes.i32), model: Ref.bits_as(k, Lanes.i32), defects: [d("big-endian", Ref.bits_big_endian(k, Lanes.i32))] },
	{ name: "to_u64x2_bits", run: |x| x.a.to_u64x2_bits().to_u128_bits(), out: v(Lanes.u64), model: Ref.bits_as(k, Lanes.u64), defects: [d("converted", Ref.converted(Lanes.u64))] },
	{ name: "plus_wrap", run: |x| x.a.plus_wrap(x.b).to_u128_bits(), out: v(k), model: Ref.plus_wrap(k), defects: [d("width", Ref.other_width(k, Ref.plus_wrap))] },
	{ name: "minus_wrap", run: |x| x.a.minus_wrap(x.b).to_u128_bits(), out: v(k), model: Ref.minus_wrap(k), defects: [d("swapped", Ref.swap(Ref.minus_wrap(k))), d("width", Ref.other_width(k, Ref.minus_wrap))] },
	{ name: "negate_wrap", run: |x| x.a.negate_wrap().to_u128_bits(), out: v(k), model: Ref.negate_wrap(k), defects: [d("saturated", Ref.negate_saturated(k)), d("not", Ref.bitwise_not(k))] },
	{ name: "bitwise_and", run: |x| x.a.bitwise_and(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_and(k), defects: [d("or", Ref.bitwise_or(k)), d("xor", Ref.bitwise_xor(k))] },
	{ name: "bitwise_or", run: |x| x.a.bitwise_or(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_or(k), defects: [d("and", Ref.bitwise_and(k)), d("xor", Ref.bitwise_xor(k))] },
	{ name: "bitwise_xor", run: |x| x.a.bitwise_xor(x.b).to_u128_bits(), out: v(k), model: Ref.bitwise_xor(k), defects: [d("or", Ref.bitwise_or(k)), d("and", Ref.bitwise_and(k))] },
	{ name: "bitwise_not", run: |x| x.a.bitwise_not().to_u128_bits(), out: v(k), model: Ref.bitwise_not(k), defects: [d("negated", Ref.negate_wrap(k))] },
	{ name: "bit_select", run: |x| x.a.bit_select(x.b, x.c).to_u128_bits(), out: v(k), model: Ref.bit_select(k), defects: [d("arms-swapped", |m| Ref.bit_select(k)({ ..m, b: m.c, c: m.b })), d("unmasked-clear", |m| Ref.bitwise_or(k)({ ..m, a: Ref.bitwise_and(k)(m), b: m.c }))] },
	{ name: "eq_lanes", run: |x| x.a.eq_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.eq_lanes(k), defects: [d("inverted", Ref.inverted(k, Ref.eq_lanes(k))), d("gte", Ref.gte_lanes(k))] },
	{ name: "gt_lanes", run: |x| x.a.gt_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.gt_lanes(k), defects: [d("gte", Ref.gte_lanes(k)), d("swapped", Ref.lt_lanes(k)), d("unsigned", Ref.other_sign(k, Ref.gt_lanes)), d("inverted", Ref.inverted(k, Ref.gt_lanes(k))), d("width", Ref.other_width(k, Ref.gt_lanes))] },
	{ name: "lt_lanes", run: |x| x.a.lt_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.lt_lanes(k), defects: [d("lte", Ref.lte_lanes(k)), d("swapped", Ref.gt_lanes(k)), d("unsigned", Ref.other_sign(k, Ref.lt_lanes)), d("inverted", Ref.inverted(k, Ref.lt_lanes(k))), d("width", Ref.other_width(k, Ref.lt_lanes))] },
	{ name: "gte_lanes", run: |x| x.a.gte_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.gte_lanes(k), defects: [d("gt", Ref.gt_lanes(k)), d("unsigned", Ref.other_sign(k, Ref.gte_lanes)), d("inverted", Ref.inverted(k, Ref.gte_lanes(k))), d("width", Ref.other_width(k, Ref.gte_lanes))] },
	{ name: "lte_lanes", run: |x| x.a.lte_lanes(x.b).to_u128_bits(), out: v(k), model: Ref.lte_lanes(k), defects: [d("lt", Ref.lt_lanes(k)), d("unsigned", Ref.other_sign(k, Ref.lte_lanes)), d("inverted", Ref.inverted(k, Ref.lte_lanes(k))), d("width", Ref.other_width(k, Ref.lte_lanes))] },
	{ name: "to_bitmask", run: |x| x.a.to_bitmask().to_u128(), out: s(Lanes.u8), model: Ref.bitmask(k), defects: [d("reversed", Ref.bitmask_reversed(k)), d("low-bit", Ref.bitmask_low_bit(k)), d("short", Ref.short_a(Ref.bitmask(k)))] },
	{ name: "any_lanes_set", run: |x| bool(x.a.any_lanes_set()), out: s(Lanes.u8), model: Ref.any_lanes_set(k), defects: [d("all", Ref.all_lanes_set(k)), d("low-bit", Ref.any_low_bit(k)), d("short", Ref.short_a(Ref.any_lanes_set(k)))] },
	{ name: "all_lanes_set", run: |x| bool(x.a.all_lanes_set()), out: s(Lanes.u8), model: Ref.all_lanes_set(k), defects: [d("any", Ref.any_lanes_set(k)), d("low-bit", Ref.all_low_bit(k)), d("short", |m| Ref.all_lanes_set(k)({ ..m, a: m.a.drop_last(1) }))] },
	{ name: "shl_wrap", run: |x| x.a.shl_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shl(k), defects: [d("unmasked", Ref.unmasked(k, Ref.shl(k), Bool.False)), d("double-mask", Ref.double_mask(k, Ref.shl(k), Bool.False)), d("width", Ref.other_width(k, Ref.shl))] },
	{ name: "shr_wrap", run: |x| x.a.shr_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shr(k), defects: [d("logical", Ref.shr_zf(k)), d("unmasked", Ref.unmasked(k, Ref.shr(k), Bool.True)), d("double-mask", Ref.double_mask(k, Ref.shr(k), Bool.True)), d("width", Ref.other_width(k, Ref.shr))] },
	{ name: "shr_zf_wrap", run: |x| x.a.shr_zf_wrap(x.count).to_u128_bits(), out: v(k), model: Ref.shr_zf(k), defects: [d("arithmetic", Ref.shr(k)), d("unmasked", Ref.unmasked(k, Ref.shr_zf(k), Bool.False)), d("width", Ref.other_width(k, Ref.shr_zf))] },
	{ name: "get_lane", run: |x| x.a.get_lane(x.index).to_i128().to_u128_wrap(), out: s(k), model: Ref.get_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.get_lane(k))), d("next", Ref.next_index(Ref.get_lane(k)))] },
	{ name: "with_lane", run: |x| x.a.with_lane(x.index, x.value.to_i64_wrap()).to_u128_bits(), out: v(k), model: Ref.with_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.with_lane(k))), d("next", Ref.next_index(Ref.with_lane(k)))] },
	{ name: "broadcast_lane", run: |x| x.a.broadcast_lane(x.index).to_u128_bits(), out: v(k), model: Ref.broadcast_lane(k), defects: [d("mirrored", Ref.mirrored_index(Ref.broadcast_lane(k))), d("next", Ref.next_index(Ref.broadcast_lane(k)))] },
	{ name: "interleave_lo", run: |x| x.a.interleave_lo(x.b).to_u128_bits(), out: v(k), model: Ref.interleave_lo(k), defects: [d("hi", Ref.interleave_hi(k)), d("swapped", Ref.swap(Ref.interleave_lo(k)))] },
	{ name: "interleave_hi", run: |x| x.a.interleave_hi(x.b).to_u128_bits(), out: v(k), model: Ref.interleave_hi(k), defects: [d("lo", Ref.interleave_lo(k)), d("swapped", Ref.swap(Ref.interleave_hi(k)))] },
	{ name: "reverse_lanes", run: |x| x.a.reverse_lanes().to_u128_bits(), out: v(k), model: Ref.reverse_lanes(k), defects: [d("bytes", Ref.reverse_bytes(k))] },
	{ name: "sum_lanes_wrap", run: |x| x.a.sum_lanes_wrap().to_i128().to_u128_wrap(), out: s(k), model: Ref.sum_in(k), defects: [d("saturated", |m| [Lanes.clamp(k, Lanes.sum(m.a))]), d("short", Ref.short_a(Ref.sum_in(k)))] },
]

property = Fuzz.target_with!({
	name: "simdI64x2",
	examples: VecCheck.examples(k, 160),
	generator: VecCheck.generator,
	test!: |case| VecCheck.run!(codec, entries, case),
	show: Str.inspect,
}).with_goals(VecCheck.goals(entries).concat(VecCheck.common_goals))

target = Star.suite([property])
