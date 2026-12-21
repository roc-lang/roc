app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecConv
import Probe
import Wide

## `Dec` to every integer type, truncating toward zero: `_try` fails unless
## the whole part fits, `_wrap` wraps it modulo 2^bits, and `to_i128` never
## fails. Also `to_attos`, `from_attos`, `to_dec` and `to_dec_try`, which
## must expose and preserve the scaled integer exactly.
convert = |x| {
	to_u8_wrap: x.to_u8_wrap(),
	to_u8_try: x.to_u8_try(),
	to_i8_wrap: x.to_i8_wrap(),
	to_i8_try: x.to_i8_try(),
	to_u16_wrap: x.to_u16_wrap(),
	to_u16_try: x.to_u16_try(),
	to_i16_wrap: x.to_i16_wrap(),
	to_i16_try: x.to_i16_try(),
	to_u32_wrap: x.to_u32_wrap(),
	to_u32_try: x.to_u32_try(),
	to_i32_wrap: x.to_i32_wrap(),
	to_i32_try: x.to_i32_try(),
	to_u64_wrap: x.to_u64_wrap(),
	to_u64_try: x.to_u64_try(),
	to_i64_wrap: x.to_i64_wrap(),
	to_i64_try: x.to_i64_try(),
	to_u128_wrap: x.to_u128_wrap(),
	to_u128_try: x.to_u128_try(),
	to_i128: x.to_i128(),
	attos: x.to_attos(),
	same: x.to_dec(),
	same_try: x.to_dec_try(),
}

observe : _ -> List(DecConv.Obs)
observe = |r| [
	DecConv.wrapped("to_u8_wrap", Wide.u8, Wide.of_u8(r.to_u8_wrap)),
	DecConv.tried("to_u8_try", Trunc, Wide.u8, r.to_u8_try.map_ok(Wide.of_u8)),
	DecConv.wrapped("to_i8_wrap", Wide.i8, Wide.of_i8(r.to_i8_wrap)),
	DecConv.tried("to_i8_try", Trunc, Wide.i8, r.to_i8_try.map_ok(Wide.of_i8)),
	DecConv.wrapped("to_u16_wrap", Wide.u16, Wide.of_u16(r.to_u16_wrap)),
	DecConv.tried("to_u16_try", Trunc, Wide.u16, r.to_u16_try.map_ok(Wide.of_u16)),
	DecConv.wrapped("to_i16_wrap", Wide.i16, Wide.of_i16(r.to_i16_wrap)),
	DecConv.tried("to_i16_try", Trunc, Wide.i16, r.to_i16_try.map_ok(Wide.of_i16)),
	DecConv.wrapped("to_u32_wrap", Wide.u32, Wide.of_u32(r.to_u32_wrap)),
	DecConv.tried("to_u32_try", Trunc, Wide.u32, r.to_u32_try.map_ok(Wide.of_u32)),
	DecConv.wrapped("to_i32_wrap", Wide.i32, Wide.of_i32(r.to_i32_wrap)),
	DecConv.tried("to_i32_try", Trunc, Wide.i32, r.to_i32_try.map_ok(Wide.of_i32)),
	DecConv.wrapped("to_u64_wrap", Wide.u64, Wide.of_u64(r.to_u64_wrap)),
	DecConv.tried("to_u64_try", Trunc, Wide.u64, r.to_u64_try.map_ok(Wide.of_u64)),
	DecConv.wrapped("to_i64_wrap", Wide.i64, Wide.of_i64(r.to_i64_wrap)),
	DecConv.tried("to_i64_try", Trunc, Wide.i64, r.to_i64_try.map_ok(Wide.of_i64)),
	DecConv.wrapped("to_u128_wrap", Wide.u128, Wide.of_u128(r.to_u128_wrap)),
	DecConv.tried("to_u128_try", Trunc, Wide.u128, r.to_u128_try.map_ok(Wide.of_u128)),
	DecConv.exact("to_i128", Trunc, Wide.i128, Wide.of_i128(r.to_i128)),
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
	{ value, stats } = Star.measure!("convDecToInt", || convert(x))
	Probe.check!("convDecToInt", Probe.none, stats)
	Probe.baseline!("convDecToInt", before)
	# The attos are the representation itself: to_attos must return them,
	# from_attos must invert it, and Dec order must follow attos order.
	if Wide.of_i128(value.attos) != a {
		crash "Dec.to_attos(${DecConv.show(a)}) returned ${Wide.show(Wide.of_i128(value.attos))}"
	}
	if value.same != x or value.same_try != Ok(x) {
		crash "Dec.to_dec or Dec.to_dec_try changed ${DecConv.show(a)}"
	}
	Star.mark!("attos")
	if a != Wide.max(Wide.i128) {
		above = DecConv.dec(Wide.add(a, Wide.small(1)))
		if !(x < above) or Wide.of_i128(Dec.to_attos(above)) != Wide.add(a, Wide.small(1)) {
			crash "Dec.from_attos broke the order above ${DecConv.show(a)}"
		}
		Star.mark!("attos order")
	}
	if a == Wide.small(0) {
		# One extra atto is a different Dec.
		if Wide.of_i128(value.attos) == Wide.small(1) {
			crash "an off-by-one atto went undetected"
		}
		if x != 0.0 or DecConv.dec(Wide.small(1500000000000000000)) != 1.5 or DecConv.dec(Wide.small(-1)) != -0.000000000000000001 {
			crash "Dec.from_attos disagreed with Dec literals"
		}
		Star.mark!("mutant:attos off by one")
	}
	DecConv.check!(a, observe(value))
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

target = Fuzz.target_with!({
	name: "convDecToInt",
	generator: DecConv.generator,
	examples: DecConv.examples,
	test!,
	show: |input| "${Str.inspect(input)} = ${DecConv.show(DecConv.attos(input))}",
}).with_goals(DecConv.goals(shape).concat(["attos", "attos order", "mutant:attos off by one"]))
