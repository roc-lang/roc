app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import FloatOrder
import HashProbe
import OraclePolicy

## Two raw F64 bit patterns tied together by `FloatOrder.related`, and a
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
fmt = FloatOrder.double

pair : Input -> (U64, U64)
pair = |input| FloatOrder.related(fmt, input.a, input.b, input.relation, input.ulps)

observe : F64, F64 -> FloatOrder.Observed
observe = |a, b| {
	is_nan: F64.is_nan(a),
	is_infinite: F64.is_infinite(a),
	is_finite: F64.is_finite(a),
	is_zero: F64.is_zero(a),
	is_negative: F64.is_negative(a),
	is_positive: F64.is_positive(a),
	is_float_eq: F64.is_float_eq(a, b),
	is_eq: F64.is_eq(a, b),
	is_gt: F64.is_gt(a, b),
	is_gte: F64.is_gte(a, b),
	is_lt: F64.is_lt(a, b),
	is_lte: F64.is_lte(a, b),
	max: F64.to_bits(F64.max(a, b)),
	min: F64.to_bits(F64.min(a, b)),
}

constants : {} -> List(U64)
constants = |{}| [F64.default(), F64.highest, F64.lowest, F64.nan, F64.infinity, F64.e, F64.pi, F64.tau].map(F64.to_bits)

## Classification, comparison, `max`/`min` and hashing must follow the bit
## model, nothing allocates, and the constants are the correctly rounded
## values of their published digits.
test! : Input => Fuzz.Outcome
test! = |input| {
	(x, y) = pair(input)
	a = F64.from_bits(x)
	b = F64.from_bits(y)
	FloatOrder.verify_constants!(fmt, constants({}), input.ulps.to_u64())

	live = Star.live_alloc_count!()
	{ value: o, stats } = Star.measure!("compare", || observe(a, b))
	if Star.live_alloc_count!() != live {
		crash "F64 comparison left a live allocation"
	}
	table = Set.single(HashProbe.Probe.{ value: a, salt: input.salt, hash: F64.to_hash })
	probe = HashProbe.Probe.{ value: b, salt: input.salt, hash: F64.to_hash }
	{ value: _, stats: hash_stats } = Star.measure!("to_hash", || table.contains(probe))
	hashes = HashProbe.classify(HashProbe.agreements(F64.to_hash, a, F64.to_hash, b, input.salt))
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
		Fuzz.example({ name: "constants", revision: "1", make: || sample(0x3ff0000000000000, 0x4000000000000000, 1) }),
		Fuzz.example({ name: "signed-zeros", revision: "1", make: || sample(0, 0x8000000000000000, 0) }),
		Fuzz.example({ name: "negative-zero", revision: "1", make: || sample(0x8000000000000000, 0, 0) }),
		Fuzz.example({ name: "nan-first", revision: "1", make: || sample(0x7ff8000000000000, 0x3ff0000000000000, 0) }),
		Fuzz.example({ name: "negative-nan-first", revision: "1", make: || sample(0xfff8000000000000, 0x3ff0000000000000, 0) }),
		Fuzz.example({ name: "nan-second", revision: "1", make: || sample(0x3ff0000000000000, 0x7ff8000000000000, 0) }),
		Fuzz.example({ name: "nan-payloads", revision: "1", make: || sample(0x7ff0000000000001, 0x7ff8000000000000, 0) }),
		Fuzz.example({ name: "infinity-above-highest", revision: "1", make: || sample(0x7ff0000000000000, 0x7fefffffffffffff, 0) }),
		Fuzz.example({ name: "negative-infinity", revision: "1", make: || sample(0xfff0000000000000, 0xffefffffffffffff, 0) }),
		Fuzz.example({ name: "opposite-signs", revision: "1", make: || sample(0x3ff0000000000000, 0xbff0000000000000, 0) }),
		Fuzz.example({ name: "least-subnormal", revision: "1", make: || sample(1, 0, 0) }),
		Fuzz.example({ name: "negative-ordering", revision: "1", make: || sample(0xbff0000000000000, 0xc000000000000000, 0) }),
		Fuzz.example({ name: "subnormal-normal-edge", revision: "1", make: || sample(0x000fffffffffffff, 0x0010000000000000, 0) }),
	],
	name: "fdF64Compare",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| {
		(x, y) = pair(input)
		Str.inspect({ a: F64.from_bits(x), b: F64.from_bits(y), a_bits: x, b_bits: y })
	},
}).with_goals(FloatOrder.goals)
