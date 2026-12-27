app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import IntConv
import Probe
import Wide

## Every integer conversion of a [I128]: `to_i8_wrap`, `to_i8_try`, `to_i16_wrap`, `to_i16_try`, `to_i32_wrap`, `to_i32_try`, `to_i64_wrap`, `to_i64_try`, `to_i128`, `to_i128_try`, `to_i128_wrap`, `to_u8_wrap`, `to_u8_try`, `to_u16_wrap`, `to_u16_try`, `to_u32_wrap`, `to_u32_try`, `to_u64_wrap`, `to_u64_try`, `to_u128_wrap`, `to_u128_try`.
## The exact `Wide` model decides each result, and no conversion allocates.
convert = |x| {
	to_i8_wrap: x.to_i8_wrap(),
	to_i8_try: x.to_i8_try(),
	to_i16_wrap: x.to_i16_wrap(),
	to_i16_try: x.to_i16_try(),
	to_i32_wrap: x.to_i32_wrap(),
	to_i32_try: x.to_i32_try(),
	to_i64_wrap: x.to_i64_wrap(),
	to_i64_try: x.to_i64_try(),
	to_i128: x.to_i128(),
	to_i128_try: x.to_i128_try(),
	to_i128_wrap: x.to_i128_wrap(),
	to_u8_wrap: x.to_u8_wrap(),
	to_u8_try: x.to_u8_try(),
	to_u16_wrap: x.to_u16_wrap(),
	to_u16_try: x.to_u16_try(),
	to_u32_wrap: x.to_u32_wrap(),
	to_u32_try: x.to_u32_try(),
	to_u64_wrap: x.to_u64_wrap(),
	to_u64_try: x.to_u64_try(),
	to_u128_wrap: x.to_u128_wrap(),
	to_u128_try: x.to_u128_try(),
}

observe = |r| [
	IntConv.wrapped("to_i8_wrap", Wide.i8, Wide.of_i8(r.to_i8_wrap)),
	IntConv.tried("to_i8_try", Wide.i8, r.to_i8_try.map_ok(Wide.of_i8)),
	IntConv.wrapped("to_i16_wrap", Wide.i16, Wide.of_i16(r.to_i16_wrap)),
	IntConv.tried("to_i16_try", Wide.i16, r.to_i16_try.map_ok(Wide.of_i16)),
	IntConv.wrapped("to_i32_wrap", Wide.i32, Wide.of_i32(r.to_i32_wrap)),
	IntConv.tried("to_i32_try", Wide.i32, r.to_i32_try.map_ok(Wide.of_i32)),
	IntConv.wrapped("to_i64_wrap", Wide.i64, Wide.of_i64(r.to_i64_wrap)),
	IntConv.tried("to_i64_try", Wide.i64, r.to_i64_try.map_ok(Wide.of_i64)),
	IntConv.exact("to_i128", Wide.i128, Wide.of_i128(r.to_i128)),
	IntConv.tried("to_i128_try", Wide.i128, r.to_i128_try.map_ok(Wide.of_i128)),
	IntConv.wrapped("to_i128_wrap", Wide.i128, Wide.of_i128(r.to_i128_wrap)),
	IntConv.wrapped("to_u8_wrap", Wide.u8, Wide.of_u8(r.to_u8_wrap)),
	IntConv.tried("to_u8_try", Wide.u8, r.to_u8_try.map_ok(Wide.of_u8)),
	IntConv.wrapped("to_u16_wrap", Wide.u16, Wide.of_u16(r.to_u16_wrap)),
	IntConv.tried("to_u16_try", Wide.u16, r.to_u16_try.map_ok(Wide.of_u16)),
	IntConv.wrapped("to_u32_wrap", Wide.u32, Wide.of_u32(r.to_u32_wrap)),
	IntConv.tried("to_u32_try", Wide.u32, r.to_u32_try.map_ok(Wide.of_u32)),
	IntConv.wrapped("to_u64_wrap", Wide.u64, Wide.of_u64(r.to_u64_wrap)),
	IntConv.tried("to_u64_try", Wide.u64, r.to_u64_try.map_ok(Wide.of_u64)),
	IntConv.wrapped("to_u128_wrap", Wide.u128, Wide.of_u128(r.to_u128_wrap)),
	IntConv.tried("to_u128_try", Wide.u128, r.to_u128_try.map_ok(Wide.of_u128)),
]

shape : List(IntConv.Obs)
shape = observe(convert(0.I128))

test! : IntConv.Input => Fuzz.Outcome
test! = |input| {
	if !IntConv.valid(input) {
		return Fuzz.reject
	}
	v = IntConv.source(input, Wide.i128)
	x = Wide.to_i128(v)
	if Wide.of_i128(x) != v {
		crash "the I128 input was built incorrectly"
	}
	before = Star.live_alloc_count!()
	{ value, stats } = Star.measure!("I128 conversions", || convert(x))
	Probe.check!("I128 conversions", Probe.none, stats)
	Probe.baseline!("I128 conversions", before)
	IntConv.check!(Wide.i128, v, observe(value))
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

target = Fuzz.target_with!({
	name: "convI128",
	generator: IntConv.generator,
	examples: IntConv.examples(Wide.i128, shape),
	test!,
	show: IntConv.show(Wide.i128),
}).with_goals(IntConv.goals(Wide.i128, shape))
