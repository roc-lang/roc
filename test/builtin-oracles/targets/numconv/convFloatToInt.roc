app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import Exact
import FloatConv
import Probe
import Wide

## `F32` and `F64` to every integer type: `_try` truncates toward zero and
## fails unless the integer part fits; `_wrap` truncates and wraps modulo
## 2^bits; NaN and the infinities fail or become zero.
convert = |s| {
	f32_to_u8_wrap: s.f32.to_u8_wrap(),
	f32_to_u8_try: s.f32.to_u8_try(),
	f32_to_i8_wrap: s.f32.to_i8_wrap(),
	f32_to_i8_try: s.f32.to_i8_try(),
	f32_to_u16_wrap: s.f32.to_u16_wrap(),
	f32_to_u16_try: s.f32.to_u16_try(),
	f32_to_i16_wrap: s.f32.to_i16_wrap(),
	f32_to_i16_try: s.f32.to_i16_try(),
	f32_to_u32_wrap: s.f32.to_u32_wrap(),
	f32_to_u32_try: s.f32.to_u32_try(),
	f32_to_i32_wrap: s.f32.to_i32_wrap(),
	f32_to_i32_try: s.f32.to_i32_try(),
	f32_to_u64_wrap: s.f32.to_u64_wrap(),
	f32_to_u64_try: s.f32.to_u64_try(),
	f32_to_i64_wrap: s.f32.to_i64_wrap(),
	f32_to_i64_try: s.f32.to_i64_try(),
	f32_to_u128_wrap: s.f32.to_u128_wrap(),
	f32_to_u128_try: s.f32.to_u128_try(),
	f32_to_i128_wrap: s.f32.to_i128_wrap(),
	f32_to_i128_try: s.f32.to_i128_try(),
	f64_to_u8_wrap: s.f64.to_u8_wrap(),
	f64_to_u8_try: s.f64.to_u8_try(),
	f64_to_i8_wrap: s.f64.to_i8_wrap(),
	f64_to_i8_try: s.f64.to_i8_try(),
	f64_to_u16_wrap: s.f64.to_u16_wrap(),
	f64_to_u16_try: s.f64.to_u16_try(),
	f64_to_i16_wrap: s.f64.to_i16_wrap(),
	f64_to_i16_try: s.f64.to_i16_try(),
	f64_to_u32_wrap: s.f64.to_u32_wrap(),
	f64_to_u32_try: s.f64.to_u32_try(),
	f64_to_i32_wrap: s.f64.to_i32_wrap(),
	f64_to_i32_try: s.f64.to_i32_try(),
	f64_to_u64_wrap: s.f64.to_u64_wrap(),
	f64_to_u64_try: s.f64.to_u64_try(),
	f64_to_i64_wrap: s.f64.to_i64_wrap(),
	f64_to_i64_try: s.f64.to_i64_try(),
	f64_to_u128_wrap: s.f64.to_u128_wrap(),
	f64_to_u128_try: s.f64.to_u128_try(),
	f64_to_i128_wrap: s.f64.to_i128_wrap(),
	f64_to_i128_try: s.f64.to_i128_try(),
}

observe : _ -> List(FloatConv.Obs)
observe = |r| [
	FloatConv.wrapped("to_u8_wrap", Exact.f32, Wide.u8, Wide.of_u8(r.f32_to_u8_wrap)),
	FloatConv.tried("to_u8_try", Trunc, Exact.f32, Wide.u8, r.f32_to_u8_try.map_ok(Wide.of_u8)),
	FloatConv.wrapped("to_i8_wrap", Exact.f32, Wide.i8, Wide.of_i8(r.f32_to_i8_wrap)),
	FloatConv.tried("to_i8_try", Trunc, Exact.f32, Wide.i8, r.f32_to_i8_try.map_ok(Wide.of_i8)),
	FloatConv.wrapped("to_u16_wrap", Exact.f32, Wide.u16, Wide.of_u16(r.f32_to_u16_wrap)),
	FloatConv.tried("to_u16_try", Trunc, Exact.f32, Wide.u16, r.f32_to_u16_try.map_ok(Wide.of_u16)),
	FloatConv.wrapped("to_i16_wrap", Exact.f32, Wide.i16, Wide.of_i16(r.f32_to_i16_wrap)),
	FloatConv.tried("to_i16_try", Trunc, Exact.f32, Wide.i16, r.f32_to_i16_try.map_ok(Wide.of_i16)),
	FloatConv.wrapped("to_u32_wrap", Exact.f32, Wide.u32, Wide.of_u32(r.f32_to_u32_wrap)),
	FloatConv.tried("to_u32_try", Trunc, Exact.f32, Wide.u32, r.f32_to_u32_try.map_ok(Wide.of_u32)),
	FloatConv.wrapped("to_i32_wrap", Exact.f32, Wide.i32, Wide.of_i32(r.f32_to_i32_wrap)),
	FloatConv.tried("to_i32_try", Trunc, Exact.f32, Wide.i32, r.f32_to_i32_try.map_ok(Wide.of_i32)),
	FloatConv.wrapped("to_u64_wrap", Exact.f32, Wide.u64, Wide.of_u64(r.f32_to_u64_wrap)),
	FloatConv.tried("to_u64_try", Trunc, Exact.f32, Wide.u64, r.f32_to_u64_try.map_ok(Wide.of_u64)),
	FloatConv.wrapped("to_i64_wrap", Exact.f32, Wide.i64, Wide.of_i64(r.f32_to_i64_wrap)),
	FloatConv.tried("to_i64_try", Trunc, Exact.f32, Wide.i64, r.f32_to_i64_try.map_ok(Wide.of_i64)),
	FloatConv.wrapped("to_u128_wrap", Exact.f32, Wide.u128, Wide.of_u128(r.f32_to_u128_wrap)),
	FloatConv.tried("to_u128_try", Trunc, Exact.f32, Wide.u128, r.f32_to_u128_try.map_ok(Wide.of_u128)),
	FloatConv.wrapped("to_i128_wrap", Exact.f32, Wide.i128, Wide.of_i128(r.f32_to_i128_wrap)),
	FloatConv.tried("to_i128_try", Trunc, Exact.f32, Wide.i128, r.f32_to_i128_try.map_ok(Wide.of_i128)),
	FloatConv.wrapped("to_u8_wrap", Exact.f64, Wide.u8, Wide.of_u8(r.f64_to_u8_wrap)),
	FloatConv.tried("to_u8_try", Trunc, Exact.f64, Wide.u8, r.f64_to_u8_try.map_ok(Wide.of_u8)),
	FloatConv.wrapped("to_i8_wrap", Exact.f64, Wide.i8, Wide.of_i8(r.f64_to_i8_wrap)),
	FloatConv.tried("to_i8_try", Trunc, Exact.f64, Wide.i8, r.f64_to_i8_try.map_ok(Wide.of_i8)),
	FloatConv.wrapped("to_u16_wrap", Exact.f64, Wide.u16, Wide.of_u16(r.f64_to_u16_wrap)),
	FloatConv.tried("to_u16_try", Trunc, Exact.f64, Wide.u16, r.f64_to_u16_try.map_ok(Wide.of_u16)),
	FloatConv.wrapped("to_i16_wrap", Exact.f64, Wide.i16, Wide.of_i16(r.f64_to_i16_wrap)),
	FloatConv.tried("to_i16_try", Trunc, Exact.f64, Wide.i16, r.f64_to_i16_try.map_ok(Wide.of_i16)),
	FloatConv.wrapped("to_u32_wrap", Exact.f64, Wide.u32, Wide.of_u32(r.f64_to_u32_wrap)),
	FloatConv.tried("to_u32_try", Trunc, Exact.f64, Wide.u32, r.f64_to_u32_try.map_ok(Wide.of_u32)),
	FloatConv.wrapped("to_i32_wrap", Exact.f64, Wide.i32, Wide.of_i32(r.f64_to_i32_wrap)),
	FloatConv.tried("to_i32_try", Trunc, Exact.f64, Wide.i32, r.f64_to_i32_try.map_ok(Wide.of_i32)),
	FloatConv.wrapped("to_u64_wrap", Exact.f64, Wide.u64, Wide.of_u64(r.f64_to_u64_wrap)),
	FloatConv.tried("to_u64_try", Trunc, Exact.f64, Wide.u64, r.f64_to_u64_try.map_ok(Wide.of_u64)),
	FloatConv.wrapped("to_i64_wrap", Exact.f64, Wide.i64, Wide.of_i64(r.f64_to_i64_wrap)),
	FloatConv.tried("to_i64_try", Trunc, Exact.f64, Wide.i64, r.f64_to_i64_try.map_ok(Wide.of_i64)),
	FloatConv.wrapped("to_u128_wrap", Exact.f64, Wide.u128, Wide.of_u128(r.f64_to_u128_wrap)),
	FloatConv.tried("to_u128_try", Trunc, Exact.f64, Wide.u128, r.f64_to_u128_try.map_ok(Wide.of_u128)),
	FloatConv.wrapped("to_i128_wrap", Exact.f64, Wide.i128, Wide.of_i128(r.f64_to_i128_wrap)),
	FloatConv.tried("to_i128_try", Trunc, Exact.f64, Wide.i128, r.f64_to_i128_try.map_ok(Wide.of_i128)),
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
	{ value, stats } = Star.measure!("convFloatToInt", || convert(s))
	Probe.check!("convFloatToInt", Probe.none, stats)
	Probe.baseline!("convFloatToInt", before)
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
	name: "convFloatToInt",
	generator: FloatConv.generator,
	examples: FloatConv.examples,
	test!,
	show: |input| "${Str.inspect(input)} = F32 ${FloatConv.f32(input).to_str()}, F64 ${FloatConv.f64(input).to_str()}",
}).with_goals(FloatConv.goals(shape))
