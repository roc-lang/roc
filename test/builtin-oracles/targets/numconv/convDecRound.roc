app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecConv
import Probe
import Wide

## `round_to_<int>_try` (halfway away from zero), `floor_to_<int>_try` and
## `ceiling_to_<int>_try` on `Dec`, and the infallible `_to_i128` forms:
## the selected integer, or `OutOfRange` when it does not fit.
convert = |x| {
	round_to_u8_try: x.round_to_u8_try(),
	round_to_i8_try: x.round_to_i8_try(),
	round_to_u16_try: x.round_to_u16_try(),
	round_to_i16_try: x.round_to_i16_try(),
	round_to_u32_try: x.round_to_u32_try(),
	round_to_i32_try: x.round_to_i32_try(),
	round_to_u64_try: x.round_to_u64_try(),
	round_to_i64_try: x.round_to_i64_try(),
	round_to_u128_try: x.round_to_u128_try(),
	round_to_i128: x.round_to_i128(),
	floor_to_u8_try: x.floor_to_u8_try(),
	floor_to_i8_try: x.floor_to_i8_try(),
	floor_to_u16_try: x.floor_to_u16_try(),
	floor_to_i16_try: x.floor_to_i16_try(),
	floor_to_u32_try: x.floor_to_u32_try(),
	floor_to_i32_try: x.floor_to_i32_try(),
	floor_to_u64_try: x.floor_to_u64_try(),
	floor_to_i64_try: x.floor_to_i64_try(),
	floor_to_u128_try: x.floor_to_u128_try(),
	floor_to_i128: x.floor_to_i128(),
	ceiling_to_u8_try: x.ceiling_to_u8_try(),
	ceiling_to_i8_try: x.ceiling_to_i8_try(),
	ceiling_to_u16_try: x.ceiling_to_u16_try(),
	ceiling_to_i16_try: x.ceiling_to_i16_try(),
	ceiling_to_u32_try: x.ceiling_to_u32_try(),
	ceiling_to_i32_try: x.ceiling_to_i32_try(),
	ceiling_to_u64_try: x.ceiling_to_u64_try(),
	ceiling_to_i64_try: x.ceiling_to_i64_try(),
	ceiling_to_u128_try: x.ceiling_to_u128_try(),
	ceiling_to_i128: x.ceiling_to_i128(),
}

observe : _ -> List(DecConv.Obs)
observe = |r| [
	DecConv.tried("round_to_u8_try", Round, Wide.u8, r.round_to_u8_try.map_ok(Wide.of_u8)),
	DecConv.tried("round_to_i8_try", Round, Wide.i8, r.round_to_i8_try.map_ok(Wide.of_i8)),
	DecConv.tried("round_to_u16_try", Round, Wide.u16, r.round_to_u16_try.map_ok(Wide.of_u16)),
	DecConv.tried("round_to_i16_try", Round, Wide.i16, r.round_to_i16_try.map_ok(Wide.of_i16)),
	DecConv.tried("round_to_u32_try", Round, Wide.u32, r.round_to_u32_try.map_ok(Wide.of_u32)),
	DecConv.tried("round_to_i32_try", Round, Wide.i32, r.round_to_i32_try.map_ok(Wide.of_i32)),
	DecConv.tried("round_to_u64_try", Round, Wide.u64, r.round_to_u64_try.map_ok(Wide.of_u64)),
	DecConv.tried("round_to_i64_try", Round, Wide.i64, r.round_to_i64_try.map_ok(Wide.of_i64)),
	DecConv.tried("round_to_u128_try", Round, Wide.u128, r.round_to_u128_try.map_ok(Wide.of_u128)),
	DecConv.exact("round_to_i128", Round, Wide.i128, Wide.of_i128(r.round_to_i128)),
	DecConv.tried("floor_to_u8_try", Floor, Wide.u8, r.floor_to_u8_try.map_ok(Wide.of_u8)),
	DecConv.tried("floor_to_i8_try", Floor, Wide.i8, r.floor_to_i8_try.map_ok(Wide.of_i8)),
	DecConv.tried("floor_to_u16_try", Floor, Wide.u16, r.floor_to_u16_try.map_ok(Wide.of_u16)),
	DecConv.tried("floor_to_i16_try", Floor, Wide.i16, r.floor_to_i16_try.map_ok(Wide.of_i16)),
	DecConv.tried("floor_to_u32_try", Floor, Wide.u32, r.floor_to_u32_try.map_ok(Wide.of_u32)),
	DecConv.tried("floor_to_i32_try", Floor, Wide.i32, r.floor_to_i32_try.map_ok(Wide.of_i32)),
	DecConv.tried("floor_to_u64_try", Floor, Wide.u64, r.floor_to_u64_try.map_ok(Wide.of_u64)),
	DecConv.tried("floor_to_i64_try", Floor, Wide.i64, r.floor_to_i64_try.map_ok(Wide.of_i64)),
	DecConv.tried("floor_to_u128_try", Floor, Wide.u128, r.floor_to_u128_try.map_ok(Wide.of_u128)),
	DecConv.exact("floor_to_i128", Floor, Wide.i128, Wide.of_i128(r.floor_to_i128)),
	DecConv.tried("ceiling_to_u8_try", Ceil, Wide.u8, r.ceiling_to_u8_try.map_ok(Wide.of_u8)),
	DecConv.tried("ceiling_to_i8_try", Ceil, Wide.i8, r.ceiling_to_i8_try.map_ok(Wide.of_i8)),
	DecConv.tried("ceiling_to_u16_try", Ceil, Wide.u16, r.ceiling_to_u16_try.map_ok(Wide.of_u16)),
	DecConv.tried("ceiling_to_i16_try", Ceil, Wide.i16, r.ceiling_to_i16_try.map_ok(Wide.of_i16)),
	DecConv.tried("ceiling_to_u32_try", Ceil, Wide.u32, r.ceiling_to_u32_try.map_ok(Wide.of_u32)),
	DecConv.tried("ceiling_to_i32_try", Ceil, Wide.i32, r.ceiling_to_i32_try.map_ok(Wide.of_i32)),
	DecConv.tried("ceiling_to_u64_try", Ceil, Wide.u64, r.ceiling_to_u64_try.map_ok(Wide.of_u64)),
	DecConv.tried("ceiling_to_i64_try", Ceil, Wide.i64, r.ceiling_to_i64_try.map_ok(Wide.of_i64)),
	DecConv.tried("ceiling_to_u128_try", Ceil, Wide.u128, r.ceiling_to_u128_try.map_ok(Wide.of_u128)),
	DecConv.exact("ceiling_to_i128", Ceil, Wide.i128, Wide.of_i128(r.ceiling_to_i128)),
]

shape : List(DecConv.Obs)
shape = observe(convert(0.0.Dec))

test! : DecConv.Input => Fuzz.Outcome
test! = |input| {
	if !DecConv.valid(input) {
		return Fuzz.reject
	}
	a = DecConv.attos(input)
	x = DecConv.dec(a)
	before = Star.live_alloc_count!()
	{ value, stats } = Star.measure!("convDecRound", || convert(x))
	Probe.check!("convDecRound", Probe.none, stats)
	Probe.baseline!("convDecRound", before)
	DecConv.check!(a, observe(value))
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

target = Fuzz.target_with!({
	name: "convDecRound",
	generator: DecConv.generator,
	examples: DecConv.examples,
	test!,
	show: |input| "${Str.inspect(input)} = ${DecConv.show(DecConv.attos(input))}",
}).with_goals(DecConv.goals(shape))
