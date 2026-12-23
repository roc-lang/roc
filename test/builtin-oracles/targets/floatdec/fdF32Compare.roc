app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import FloatOrder
import HashProbe
import OraclePolicy

## Two raw F32 bit patterns tied together by `FloatOrder.related`, and a
## salt for the hash trials.
Input := { a : FloatOrder.Piece, b : FloatOrder.Piece, relation : U8, ulps : U8, salt : U64 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			a: FloatOrder.piece,
			b: FloatOrder.piece,
			relation: Fuzz.u8_in(0, 5),
			ulps: Fuzz.u8_in(0, 3),
			salt: Fuzz.u64,
		}.Fuzz
	}
}

fmt : FloatOrder.Format
fmt = FloatOrder.single

pair : Input -> (U64, U64)
pair = |input| FloatOrder.related(fmt, input.a, input.b, input.relation, input.ulps)

observe : F32, F32 -> FloatOrder.Observed
observe = |a, b| {
	is_nan: F32.is_nan(a),
	is_infinite: F32.is_infinite(a),
	is_finite: F32.is_finite(a),
	is_zero: F32.is_zero(a),
	is_negative: F32.is_negative(a),
	is_positive: F32.is_positive(a),
	is_float_eq: F32.is_float_eq(a, b),
	is_eq: F32.is_eq(a, b),
	is_gt: F32.is_gt(a, b),
	is_gte: F32.is_gte(a, b),
	is_lt: F32.is_lt(a, b),
	is_lte: F32.is_lte(a, b),
	max: F32.to_bits(F32.max(a, b)).to_u64(),
	min: F32.to_bits(F32.min(a, b)).to_u64(),
}

constants : {} -> List(U64)
constants = |{}| [F32.default(), F32.highest, F32.lowest, F32.nan, F32.infinity, F32.e, F32.pi, F32.tau].map(|c| F32.to_bits(c).to_u64())

## Classification, comparison, `max`/`min` and hashing must follow the bit
## model, nothing allocates, and the constants are the correctly rounded
## values of their published digits.
test! : Input => Fuzz.Outcome
test! = |input| {
	(x, y) = pair(input)
	a = F32.from_bits(x.to_u32_wrap())
	b = F32.from_bits(y.to_u32_wrap())
	FloatOrder.verify_constants!(fmt, constants({}), input.ulps.to_u64())

	live = Star.live_alloc_count!()
	{ value: o, stats } = Star.measure!("compare", || observe(a, b))
	if Star.live_alloc_count!() != live {
		crash "F32 comparison left a live allocation"
	}
	table = Set.single(HashProbe.Probe.{ value: a, salt: input.salt, hash: F32.to_hash })
	probe = HashProbe.Probe.{ value: b, salt: input.salt, hash: F32.to_hash }
	{ value: _, stats: hash_stats } = Star.measure!("to_hash", || table.contains(probe))
	hashes = HashProbe.classify(HashProbe.agreements(F32.to_hash, a, F32.to_hash, b, input.salt))
	allocations = OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes + hash_stats.allocs + hash_stats.reallocs + hash_stats.requested_bytes)
	FloatOrder.verify!(fmt, x, y, o, hashes, allocations)
	Fuzz.keep
}

## Raw bits through the arbitrary-bits piece; `ulps` doubles as the nudge
## for the constant witnesses.
sample : U64, U64, U8 -> Input
sample = |x, y, ulps| Input.{ a: { kind: 1, raw: x }, b: { kind: 1, raw: y }, relation: 0, ulps, salt: 0x2545f4914f6cdd1d }

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "constants", revision: "1", make: || sample(0x3f800000, 0x40000000, 1) }),
		Fuzz.example({ name: "signed-zeros", revision: "1", make: || sample(0, 0x80000000, 0) }),
		Fuzz.example({ name: "negative-zero", revision: "1", make: || sample(0x80000000, 0, 0) }),
		Fuzz.example({ name: "nan-first", revision: "1", make: || sample(0x7fc00000, 0x3f800000, 0) }),
		Fuzz.example({ name: "negative-nan-first", revision: "1", make: || sample(0xffc00000, 0x3f800000, 0) }),
		Fuzz.example({ name: "nan-second", revision: "1", make: || sample(0x3f800000, 0x7fc00000, 0) }),
		Fuzz.example({ name: "nan-payloads", revision: "1", make: || sample(0x7f800001, 0x7fc00000, 0) }),
		Fuzz.example({ name: "infinity-above-highest", revision: "1", make: || sample(0x7f800000, 0x7f7fffff, 0) }),
		Fuzz.example({ name: "negative-infinity", revision: "1", make: || sample(0xff800000, 0xff7fffff, 0) }),
		Fuzz.example({ name: "opposite-signs", revision: "1", make: || sample(0x3f800000, 0xbf800000, 0) }),
		Fuzz.example({ name: "least-subnormal", revision: "1", make: || sample(1, 0, 0) }),
		Fuzz.example({ name: "negative-ordering", revision: "1", make: || sample(0xbf800000, 0xc0000000, 0) }),
		Fuzz.example({ name: "subnormal-normal-edge", revision: "1", make: || sample(0x007fffff, 0x00800000, 0) }),
	],
	name: "fdF32Compare",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| {
		(x, y) = pair(input)
		Str.inspect({ a: F32.from_bits(x.to_u32_wrap()), b: F32.from_bits(y.to_u32_wrap()), a_bits: x, b_bits: y })
	},
}).with_goals(FloatOrder.goals)
