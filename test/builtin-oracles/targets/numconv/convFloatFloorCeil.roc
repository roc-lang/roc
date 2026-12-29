app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import Exact
import FloatConv
import Probe
import Wide

## `floor_to_<int>_try` and `ceiling_to_<int>_try` on `F32` and `F64`: the
## integer below or above, or `OutOfRange` when it does not fit or the input
## is NaN or infinite.
convert = |s| {
	f32_floor_to_u8_try: s.f32.floor_to_u8_try(),
	f32_floor_to_i8_try: s.f32.floor_to_i8_try(),
	f32_floor_to_u16_try: s.f32.floor_to_u16_try(),
	f32_floor_to_i16_try: s.f32.floor_to_i16_try(),
	f32_floor_to_u32_try: s.f32.floor_to_u32_try(),
	f32_floor_to_i32_try: s.f32.floor_to_i32_try(),
	f32_floor_to_u64_try: s.f32.floor_to_u64_try(),
	f32_floor_to_i64_try: s.f32.floor_to_i64_try(),
	f32_floor_to_u128_try: s.f32.floor_to_u128_try(),
	f32_floor_to_i128_try: s.f32.floor_to_i128_try(),
	f32_ceiling_to_u8_try: s.f32.ceiling_to_u8_try(),
	f32_ceiling_to_i8_try: s.f32.ceiling_to_i8_try(),
	f32_ceiling_to_u16_try: s.f32.ceiling_to_u16_try(),
	f32_ceiling_to_i16_try: s.f32.ceiling_to_i16_try(),
	f32_ceiling_to_u32_try: s.f32.ceiling_to_u32_try(),
	f32_ceiling_to_i32_try: s.f32.ceiling_to_i32_try(),
	f32_ceiling_to_u64_try: s.f32.ceiling_to_u64_try(),
	f32_ceiling_to_i64_try: s.f32.ceiling_to_i64_try(),
	f32_ceiling_to_u128_try: s.f32.ceiling_to_u128_try(),
	f32_ceiling_to_i128_try: s.f32.ceiling_to_i128_try(),
	f64_floor_to_u8_try: s.f64.floor_to_u8_try(),
	f64_floor_to_i8_try: s.f64.floor_to_i8_try(),
	f64_floor_to_u16_try: s.f64.floor_to_u16_try(),
	f64_floor_to_i16_try: s.f64.floor_to_i16_try(),
	f64_floor_to_u32_try: s.f64.floor_to_u32_try(),
	f64_floor_to_i32_try: s.f64.floor_to_i32_try(),
	f64_floor_to_u64_try: s.f64.floor_to_u64_try(),
	f64_floor_to_i64_try: s.f64.floor_to_i64_try(),
	f64_floor_to_u128_try: s.f64.floor_to_u128_try(),
	f64_floor_to_i128_try: s.f64.floor_to_i128_try(),
	f64_ceiling_to_u8_try: s.f64.ceiling_to_u8_try(),
	f64_ceiling_to_i8_try: s.f64.ceiling_to_i8_try(),
	f64_ceiling_to_u16_try: s.f64.ceiling_to_u16_try(),
	f64_ceiling_to_i16_try: s.f64.ceiling_to_i16_try(),
	f64_ceiling_to_u32_try: s.f64.ceiling_to_u32_try(),
	f64_ceiling_to_i32_try: s.f64.ceiling_to_i32_try(),
	f64_ceiling_to_u64_try: s.f64.ceiling_to_u64_try(),
	f64_ceiling_to_i64_try: s.f64.ceiling_to_i64_try(),
	f64_ceiling_to_u128_try: s.f64.ceiling_to_u128_try(),
	f64_ceiling_to_i128_try: s.f64.ceiling_to_i128_try(),
}

observe : _ -> List(FloatConv.Obs)
observe = |r| [
	FloatConv.tried("floor_to_u8_try", Floor, Exact.f32, Wide.u8, r.f32_floor_to_u8_try.map_ok(Wide.of_u8)),
	FloatConv.tried("floor_to_i8_try", Floor, Exact.f32, Wide.i8, r.f32_floor_to_i8_try.map_ok(Wide.of_i8)),
	FloatConv.tried("floor_to_u16_try", Floor, Exact.f32, Wide.u16, r.f32_floor_to_u16_try.map_ok(Wide.of_u16)),
	FloatConv.tried("floor_to_i16_try", Floor, Exact.f32, Wide.i16, r.f32_floor_to_i16_try.map_ok(Wide.of_i16)),
	FloatConv.tried("floor_to_u32_try", Floor, Exact.f32, Wide.u32, r.f32_floor_to_u32_try.map_ok(Wide.of_u32)),
	FloatConv.tried("floor_to_i32_try", Floor, Exact.f32, Wide.i32, r.f32_floor_to_i32_try.map_ok(Wide.of_i32)),
	FloatConv.tried("floor_to_u64_try", Floor, Exact.f32, Wide.u64, r.f32_floor_to_u64_try.map_ok(Wide.of_u64)),
	FloatConv.tried("floor_to_i64_try", Floor, Exact.f32, Wide.i64, r.f32_floor_to_i64_try.map_ok(Wide.of_i64)),
	FloatConv.tried("floor_to_u128_try", Floor, Exact.f32, Wide.u128, r.f32_floor_to_u128_try.map_ok(Wide.of_u128)),
	FloatConv.tried("floor_to_i128_try", Floor, Exact.f32, Wide.i128, r.f32_floor_to_i128_try.map_ok(Wide.of_i128)),
	FloatConv.tried("ceiling_to_u8_try", Ceil, Exact.f32, Wide.u8, r.f32_ceiling_to_u8_try.map_ok(Wide.of_u8)),
	FloatConv.tried("ceiling_to_i8_try", Ceil, Exact.f32, Wide.i8, r.f32_ceiling_to_i8_try.map_ok(Wide.of_i8)),
	FloatConv.tried("ceiling_to_u16_try", Ceil, Exact.f32, Wide.u16, r.f32_ceiling_to_u16_try.map_ok(Wide.of_u16)),
	FloatConv.tried("ceiling_to_i16_try", Ceil, Exact.f32, Wide.i16, r.f32_ceiling_to_i16_try.map_ok(Wide.of_i16)),
	FloatConv.tried("ceiling_to_u32_try", Ceil, Exact.f32, Wide.u32, r.f32_ceiling_to_u32_try.map_ok(Wide.of_u32)),
	FloatConv.tried("ceiling_to_i32_try", Ceil, Exact.f32, Wide.i32, r.f32_ceiling_to_i32_try.map_ok(Wide.of_i32)),
	FloatConv.tried("ceiling_to_u64_try", Ceil, Exact.f32, Wide.u64, r.f32_ceiling_to_u64_try.map_ok(Wide.of_u64)),
	FloatConv.tried("ceiling_to_i64_try", Ceil, Exact.f32, Wide.i64, r.f32_ceiling_to_i64_try.map_ok(Wide.of_i64)),
	FloatConv.tried("ceiling_to_u128_try", Ceil, Exact.f32, Wide.u128, r.f32_ceiling_to_u128_try.map_ok(Wide.of_u128)),
	FloatConv.tried("ceiling_to_i128_try", Ceil, Exact.f32, Wide.i128, r.f32_ceiling_to_i128_try.map_ok(Wide.of_i128)),
	FloatConv.tried("floor_to_u8_try", Floor, Exact.f64, Wide.u8, r.f64_floor_to_u8_try.map_ok(Wide.of_u8)),
	FloatConv.tried("floor_to_i8_try", Floor, Exact.f64, Wide.i8, r.f64_floor_to_i8_try.map_ok(Wide.of_i8)),
	FloatConv.tried("floor_to_u16_try", Floor, Exact.f64, Wide.u16, r.f64_floor_to_u16_try.map_ok(Wide.of_u16)),
	FloatConv.tried("floor_to_i16_try", Floor, Exact.f64, Wide.i16, r.f64_floor_to_i16_try.map_ok(Wide.of_i16)),
	FloatConv.tried("floor_to_u32_try", Floor, Exact.f64, Wide.u32, r.f64_floor_to_u32_try.map_ok(Wide.of_u32)),
	FloatConv.tried("floor_to_i32_try", Floor, Exact.f64, Wide.i32, r.f64_floor_to_i32_try.map_ok(Wide.of_i32)),
	FloatConv.tried("floor_to_u64_try", Floor, Exact.f64, Wide.u64, r.f64_floor_to_u64_try.map_ok(Wide.of_u64)),
	FloatConv.tried("floor_to_i64_try", Floor, Exact.f64, Wide.i64, r.f64_floor_to_i64_try.map_ok(Wide.of_i64)),
	FloatConv.tried("floor_to_u128_try", Floor, Exact.f64, Wide.u128, r.f64_floor_to_u128_try.map_ok(Wide.of_u128)),
	FloatConv.tried("floor_to_i128_try", Floor, Exact.f64, Wide.i128, r.f64_floor_to_i128_try.map_ok(Wide.of_i128)),
	FloatConv.tried("ceiling_to_u8_try", Ceil, Exact.f64, Wide.u8, r.f64_ceiling_to_u8_try.map_ok(Wide.of_u8)),
	FloatConv.tried("ceiling_to_i8_try", Ceil, Exact.f64, Wide.i8, r.f64_ceiling_to_i8_try.map_ok(Wide.of_i8)),
	FloatConv.tried("ceiling_to_u16_try", Ceil, Exact.f64, Wide.u16, r.f64_ceiling_to_u16_try.map_ok(Wide.of_u16)),
	FloatConv.tried("ceiling_to_i16_try", Ceil, Exact.f64, Wide.i16, r.f64_ceiling_to_i16_try.map_ok(Wide.of_i16)),
	FloatConv.tried("ceiling_to_u32_try", Ceil, Exact.f64, Wide.u32, r.f64_ceiling_to_u32_try.map_ok(Wide.of_u32)),
	FloatConv.tried("ceiling_to_i32_try", Ceil, Exact.f64, Wide.i32, r.f64_ceiling_to_i32_try.map_ok(Wide.of_i32)),
	FloatConv.tried("ceiling_to_u64_try", Ceil, Exact.f64, Wide.u64, r.f64_ceiling_to_u64_try.map_ok(Wide.of_u64)),
	FloatConv.tried("ceiling_to_i64_try", Ceil, Exact.f64, Wide.i64, r.f64_ceiling_to_i64_try.map_ok(Wide.of_i64)),
	FloatConv.tried("ceiling_to_u128_try", Ceil, Exact.f64, Wide.u128, r.f64_ceiling_to_u128_try.map_ok(Wide.of_u128)),
	FloatConv.tried("ceiling_to_i128_try", Ceil, Exact.f64, Wide.i128, r.f64_ceiling_to_i128_try.map_ok(Wide.of_i128)),
]

shape : List(FloatConv.Obs)
shape = observe(convert({ f32: 0.0.F32, f64: 0.0.F64 }))

test! : FloatConv.Input => Fuzz.Outcome
test! = |input| {
	if !FloatConv.valid(input) {
		return Fuzz.reject
	}
	s = { f32: FloatConv.f32(input), f64: FloatConv.f64(input) }
	before = Star.live_alloc_count!()
	{ value, stats } = Star.measure!("convFloatFloorCeil", || convert(s))
	Probe.check!("convFloatFloorCeil", Probe.none, stats)
	Probe.baseline!("convFloatFloorCeil", before)
	# One bit pattern per format: F32 bits in the low half, F64 bits whole.
	f32_bits = FloatConv.bits(input, Exact.f32)
	f64_bits = FloatConv.bits(input, Exact.f64)
	if (!s.f32.is_nan() and s.f32.to_bits().to_u64() != f32_bits) or (!s.f64.is_nan() and s.f64.to_bits() != f64_bits) {
		crash "the float inputs were built incorrectly"
	}
	all = observe(value)
	FloatConv.check!(f32_bits, all.keep_if(|o| o.fmt == Exact.f32))
	FloatConv.check!(f64_bits, all.keep_if(|o| o.fmt == Exact.f64))
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

target = Fuzz.target_with!({
	name: "convFloatFloorCeil",
	generator: FloatConv.generator,
	examples: FloatConv.examples,
	test!,
	show: |input| "${Str.inspect(input)} = F32 ${FloatConv.f32(input).to_str()}, F64 ${FloatConv.f64(input).to_str()}",
}).with_goals(FloatConv.goals(shape))
