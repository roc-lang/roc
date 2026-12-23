app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecModel
import HashProbe
import OraclePolicy

## Two composed values tied together by `DecModel.related` (equal, negated,
## a few attos apart, ...) and a salt for the hash trials.
Input := { a : DecModel.Piece, b : DecModel.Piece, relation : U8, nudge : I8, salt : U64 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			a: DecModel.piece,
			b: DecModel.piece,
			relation: Fuzz.u8_in(0, 7),
			nudge: Fuzz.i8,
			salt: Fuzz.u64,
		}.Fuzz
	}
}

pair : Input -> (I128, I128)
pair = |input| DecModel.related(input.a, input.b, input.relation, input.nudge)

Order : [Before, Same, After]

## The order of two attos counts from their words: the signed high halves
## first, then the unsigned low halves. No 128-bit comparison is involved.
order : I128, I128 -> Order
order = |x, y| {
	x_hi = x.shr_wrap(64).to_i64_wrap()
	y_hi = y.shr_wrap(64).to_i64_wrap()
	x_lo = x.to_u64_wrap()
	y_lo = y.to_u64_wrap()
	if x_hi < y_hi {
		Before
	} else if x_hi > y_hi {
		After
	} else if x_lo < y_lo {
		Before
	} else if x_lo > y_lo {
		After
	} else {
		Same
	}
}

Observed : {
	is_zero : Bool,
	is_negative : Bool,
	is_positive : Bool,
	is_eq : Bool,
	is_gt : Bool,
	is_gte : Bool,
	is_lt : Bool,
	is_lte : Bool,
	order : Order,
	max : Dec,
	min : Dec,
}

observe : Dec, Dec -> Observed
observe = |a, b| {
	is_zero: Dec.is_zero(a),
	is_negative: Dec.is_negative(a),
	is_positive: Dec.is_positive(a),
	is_eq: Dec.is_eq(a, b),
	is_gt: Dec.is_gt(a, b),
	is_gte: Dec.is_gte(a, b),
	is_lt: Dec.is_lt(a, b),
	is_lte: Dec.is_lte(a, b),
	order: Dec.order_relative_to(a, b),
	max: Dec.max(a, b),
	min: Dec.min(a, b),
}

Failure : [Correct, WrongZero, WrongNegative, WrongPositive, WrongEq, WrongGt, WrongGte, WrongLt, WrongLte, WrongOrder, WrongMax, WrongMin, WrongHash, Allocated]

judge : I128, I128, Observed, HashProbe.Hashes, U64 -> Failure
judge = |x, y, o, hashes, allocations| {
	xy = order(x, y)
	sign = order(x, 0)
	greater = if (xy == After) x else y
	lesser = if (xy == Before) x else y
	expected_hashes = if (xy == Same) Equal else Different
	if allocations != 0 {
		Allocated
	} else if o.is_zero != (sign == Same) {
		WrongZero
	} else if o.is_negative != (sign == Before) {
		WrongNegative
	} else if o.is_positive != (sign == After) {
		WrongPositive
	} else if o.is_eq != (xy == Same) {
		WrongEq
	} else if o.is_gt != (xy == After) {
		WrongGt
	} else if o.is_gte != (xy != Before) {
		WrongGte
	} else if o.is_lt != (xy == Before) {
		WrongLt
	} else if o.is_lte != (xy != After) {
		WrongLte
	} else if o.order != xy {
		WrongOrder
	} else if Dec.to_attos(o.max) != greater {
		WrongMax
	} else if Dec.to_attos(o.min) != lesser {
		WrongMin
	} else if hashes != expected_hashes {
		WrongHash
	} else {
		Correct
	}
}

## Truncations of the constants' decimal expansions to 18 places, from
## published digits: pi = 3.14159265358979323846..., e = 2.71828182845904523536...,
## tau = 6.28318530717958647692...
golden : List((Str, I128))
golden = [
	("default", 0),
	("highest", I128.highest),
	("lowest", I128.lowest),
	("pi", 3_141_592_653_589_793_238),
	("e", 2_718_281_828_459_045_235),
	("tau", 6_283_185_307_179_586_476),
]

constants : {} -> List(I128)
constants = |{}| [Dec.default(), Dec.highest, Dec.lowest, Dec.pi, Dec.e, Dec.tau].map(Dec.to_attos)

## The names of the constants that differ from the golden table, in order.
wrong_constants : List(I128) -> List(Str)
wrong_constants = |actual| {
	var $wrong = []
	var $i = 0
	for (name, expected) in golden {
		if actual.get($i) != Ok(expected) {
			$wrong = $wrong.append(name)
		}
		$i = $i + 1
	}
	$wrong
}

mutant! : Str, I128, I128, Observed, HashProbe.Hashes, Failure => {}
mutant! = |goal, x, y, faulty, hashes, failure| {
	if judge(x, y, faulty, hashes, 0) != failure {
		crash "${goal} went undetected for ${Str.inspect((Dec.from_attos(x), Dec.from_attos(y)))}"
	}
	Star.mark!(goal)
}

witness! : I128, I128, Observed, HashProbe.Hashes => {}
witness! = |x, y, o, hashes| {
	a = Dec.from_attos(x)
	b = Dec.from_attos(y)
	if x == y and x == 5 * DecModel.scale_i {
		Star.mark!("equal")
		mutant!("mutant:gt-includes-equal", x, y, { ..o, is_gt: Bool.True }, hashes, WrongGt)
		mutant!("mutant:lte-excludes-equal", x, y, { ..o, is_lte: Bool.False }, hashes, WrongLte)
		mutant!("mutant:hash-salted-by-address", x, y, o, Different, WrongHash)
	}
	if x == DecModel.scale_i and y == 2 * DecModel.scale_i {
		Star.mark!("ordered")
		mutant!("mutant:order-swapped", x, y, { ..o, order: After }, hashes, WrongOrder)
		mutant!("mutant:max-returns-first", x, y, { ..o, max: a }, hashes, WrongMax)
		mutant!("mutant:min-returns-second", x, y, { ..o, min: b }, hashes, WrongMin)
	}
	# Unsigned comparison of the attos would put the lowest value last.
	if x == I128.lowest and y == 1 {
		Star.mark!("lowest below one atto")
		mutant!("mutant:unsigned-compare", x, y, { ..o, is_lt: Bool.False }, hashes, WrongLt)
		mutant!("mutant:negative-by-high-bit-clear", x, y, { ..o, is_negative: Bool.False }, hashes, WrongNegative)
	}
	# Two values that differ only in their low 64 bits.
	if x == 0 and y == 1 {
		Star.mark!("low word only")
		mutant!("mutant:compare-high-word", x, y, { ..o, is_eq: Bool.True }, hashes, WrongEq)
		mutant!("mutant:hash-high-word", x, y, o, Equal, WrongHash)
		mutant!("mutant:zero-within-an-atto", x, y, { ..o, is_zero: Bool.False }, hashes, WrongZero)
		mutant!("mutant:gte-inverted", x, y, { ..o, is_gte: Bool.True }, hashes, WrongGte)
	}
	if x == 1 and y == 0 {
		Star.mark!("one atto")
		mutant!("mutant:positive-misses-an-atto", x, y, { ..o, is_positive: Bool.False }, hashes, WrongPositive)
	}
	if judge(x, y, o, hashes, 1) != Allocated {
		crash "a heap allocation went undetected"
	}
	Star.mark!("mutant:allocates")
}

## Predicates, comparisons, ordering and min/max must agree with the word
## order model; values hash equally exactly when they are equal; nothing
## allocates; and the constants are the truncated published digits.
test! : Input => Fuzz.Outcome
test! = |input| {
	(x, y) = pair(input)
	a = Dec.from_attos(x)
	b = Dec.from_attos(y)
	actual_constants = constants({})
	for name in wrong_constants(actual_constants) {
		crash "Dec.${name} is not the expected constant"
	}
	Star.mark!("constants")
	# Rounding the expansions instead of truncating them adds one atto to
	# pi and tau. The constants example supplies that atto as its nudge.
	if input.nudge == 1 {
		atto = input.nudge.to_i128()
		pi = Dec.to_attos(Dec.pi)
		tau = Dec.to_attos(Dec.tau)
		if wrong_constants(actual_constants.set(3, pi + atto) ?? []) != ["pi"] {
			crash "a rounded pi went undetected"
		}
		Star.mark!("mutant:rounded-pi")
		if wrong_constants(actual_constants.set(5, tau + atto) ?? []) != ["tau"] {
			crash "a rounded tau went undetected"
		}
		Star.mark!("mutant:rounded-tau")
	}
	live = Star.live_alloc_count!()
	{ value: o, stats } = Star.measure!("compare", || observe(a, b))
	if Star.live_alloc_count!() != live {
		crash "Dec comparison left a live allocation"
	}

	# Probe tables are built outside the measurement; only the lookup,
	# which hashes the probe with `Dec.to_hash`, is measured.
	table = Set.single(HashProbe.Probe.{ value: a, salt: input.salt, hash: Dec.to_hash })
	probe = HashProbe.Probe.{ value: b, salt: input.salt, hash: Dec.to_hash }
	{ value: _, stats: hash_stats } = Star.measure!("to_hash", || table.contains(probe))
	hashes = HashProbe.classify(HashProbe.agreements(Dec.to_hash, a, Dec.to_hash, b, input.salt))

	allocations = OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes + hash_stats.allocs + hash_stats.reallocs + hash_stats.requested_bytes)
	failure = judge(x, y, o, hashes, allocations)
	if failure != Correct {
		crash "Dec comparison ${Str.inspect(failure)} for ${Str.inspect((a, b))}: ${Str.inspect(o)}, hashes ${Str.inspect(hashes)}"
	}
	witness!(x, y, o, hashes)
	Fuzz.keep
}

sample : I128, I128 -> Input
sample = |x, y| nudged(x, y, 0)

nudged : I128, I128, I8 -> Input
nudged = |x, y, nudge| {
	piece = |raw| { kind: 1, hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap() }
	Input.{ a: piece(x), b: piece(y), relation: 0, nudge, salt: 0x9e3779b97f4a7c15 }
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "constants", revision: "1", make: || nudged(0, 0, 1) }),
		Fuzz.example({ name: "equal", revision: "1", make: || sample(5 * DecModel.scale_i, 5 * DecModel.scale_i) }),
		Fuzz.example({ name: "ordered", revision: "1", make: || sample(DecModel.scale_i, 2 * DecModel.scale_i) }),
		Fuzz.example({ name: "lowest-below-one-atto", revision: "1", make: || sample(I128.lowest, 1) }),
		Fuzz.example({ name: "low-word-only", revision: "1", make: || sample(0, 1) }),
		Fuzz.example({ name: "one-atto", revision: "1", make: || sample(1, 0) }),
		Fuzz.example({ name: "bounds", revision: "1", make: || sample(I128.highest, I128.lowest) }),
		Fuzz.example({ name: "negatives", revision: "1", make: || sample(-1, -2) }),
		# Equal high words; a signed comparison of the low words would put
		# 2^63 below one.
		Fuzz.example({ name: "high-word-only", revision: "1", make: || sample(0, 18_446_744_073_709_551_616) }),
		Fuzz.example({ name: "low-word-top-bit", revision: "1", make: || sample(0x8000_0000_0000_0000, 1) }),
	],
	name: "fdDecCompare",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| {
		(x, y) = pair(input)
		Str.inspect({ a: Dec.from_attos(x), b: Dec.from_attos(y) })
	},
}).with_goals([
	"compare",
	"to_hash",
	"constants",
	"mutant:rounded-pi",
	"mutant:rounded-tau",
	"equal",
	"ordered",
	"lowest below one atto",
	"low word only",
	"one atto",
	"mutant:gt-includes-equal",
	"mutant:lte-excludes-equal",
	"mutant:hash-salted-by-address",
	"mutant:order-swapped",
	"mutant:max-returns-first",
	"mutant:min-returns-second",
	"mutant:unsigned-compare",
	"mutant:negative-by-high-bit-clear",
	"mutant:compare-high-word",
	"mutant:hash-high-word",
	"mutant:zero-within-an-atto",
	"mutant:gte-inverted",
	"mutant:positive-misses-an-atto",
	"mutant:allocates",
])
