app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import IntModel

## Comparison, predicates, constants and hashing for all ten integer types:
## `is_eq`, `is_gt`, `is_gte`, `is_lt`, `is_lte`, `order_relative_to`,
## `min`, `max`, `is_zero`, `is_even`, `is_odd`, `is_positive` and
## `is_negative` (signed types), `default`, `highest`, `lowest` and
## `to_hash`. The reference orders exact values (an I128, or the sign and
## two-limb magnitude for U128 and I128) and takes parity from the low bit.
## Every operation must allocate nothing.
##
## `to_hash` has no observable output of its own: `Hasher` has no public
## constructor or accessor, so its contract is checked through `Dict`, the
## builtin that consumes it. Equal values reached by different computations
## (wrapping round trips, double complements, zero shifts) must find each
## other's entries, distinct values must keep distinct entries, and a lookup
## must allocate nothing.
Input : { a : IntModel.Pick, b : IntModel.Pick, k : IntModel.Pick }

Order : [Before, Same, After]

Compared(t) : {
	is_eq : Bool,
	is_gt : Bool,
	is_gte : Bool,
	is_lt : Bool,
	is_lte : Bool,
	order : Order,
	min : t,
	max : t,
	is_zero : Bool,
	is_even : Bool,
	is_odd : Bool,
}

judge : IntModel.Width(t, u, m), m, m, Compared(t) -> List(Str)
	where [t.is_eq : t, t -> Bool]
judge = |w, am, bm, got| {
	model = w.model
	order = (model.compare)(am, bm)
	of = w.of
	odd = (model.odd)(am)
	[
		("is_eq", got.is_eq == (order == Equal)),
		("is_gt", got.is_gt == (order == Greater)),
		("is_gte", got.is_gte == (order != Less)),
		("is_lt", got.is_lt == (order == Less)),
		("is_lte", got.is_lte == (order != Greater)),
		(
			"order_relative_to",
			got.order == (
				match order {
					Less => Before
					Equal => Same
					Greater => After
				}
			),
		),
		("min", got.min == of(if (order == Greater) bm else am)),
		("max", got.max == of(if (order == Less) bm else am)),
		("is_zero", got.is_zero == (model.same)(am, model.zero)),
		("is_even", got.is_even == !odd),
		("is_odd", got.is_odd == odd),
	].keep_if(|(_, ok)| !ok).map(|(label, _)| label)
}

witness! : List(Str), Str, Str => {}
witness! = |problems, clause, label| {
	if !problems.contains(clause) {
		crash "${label} was not detected by the ${clause} check"
	}
	Star.mark!(label)
}

## A Dict lookup reduced to whether it found the expected entry.
LookupVerdict : [Found, Missed, WrongEntry]

lookup_verdict : Try(U64, [KeyNotFound]), Try(U64, [KeyNotFound]) -> LookupVerdict
lookup_verdict = |expected, actual| match (expected, actual) {
	(Ok(e), Ok(v)) => if (e == v) Found else WrongEntry
	(Ok(_), Err(_)) => Missed
	(Err(_), Ok(_)) => WrongEntry
	(Err(_), Err(_)) => Found
}

check! : IntModel.Width(t, u, m), Input => {}
	where [
		t.is_eq : t, t -> Bool,
		t.is_gt : t, t -> Bool,
		t.is_gte : t, t -> Bool,
		t.is_lt : t, t -> Bool,
		t.is_lte : t, t -> Bool,
		t.order_relative_to : t, t -> [Before, Same, After],
		t.min : t, t -> t,
		t.max : t, t -> t,
		t.is_zero : t -> Bool,
		t.is_even : t -> Bool,
		t.is_odd : t -> Bool,
		t.to_hash : t, Hasher -> Hasher,
		t.plus_wrap : t, t -> t,
		t.minus_wrap : t, t -> t,
		t.bitwise_xor : t, t -> t,
		t.bitwise_not : t -> t,
		t.shl_wrap : t, U8 -> t,
	]
check! = |w, input| {
	model = w.model
	name = model.name
	of = w.of
	am = (model.pick)(input.a)
	bm = (model.pick)(input.b)
	km = (model.pick)(input.k)
	a = of(am)
	b = of(bm)
	got = {
		is_eq: IntModel.none!("is_eq", || a.is_eq(b)),
		is_gt: IntModel.none!("is_gt", || a.is_gt(b)),
		is_gte: IntModel.none!("is_gte", || a.is_gte(b)),
		is_lt: IntModel.none!("is_lt", || a.is_lt(b)),
		is_lte: IntModel.none!("is_lte", || a.is_lte(b)),
		order: IntModel.none!("order_relative_to", || a.order_relative_to(b)),
		min: IntModel.none!("min", || a.min(b)),
		max: IntModel.none!("max", || a.max(b)),
		is_zero: IntModel.none!("is_zero", || a.is_zero()),
		is_even: IntModel.none!("is_even", || a.is_even()),
		is_odd: IntModel.none!("is_odd", || a.is_odd()),
	}
	problems = judge(w, am, bm, got)
	if !problems.is_empty() {
		crash "${name} ${(model.show)(am)}, ${(model.show)(bm)}: wrong ${Str.inspect(problems)} in ${Str.inspect(got)}"
	}

	order = (model.compare)(am, bm)
	if order == Equal {
		Star.mark!("${name} equal operands")
		witness!(judge(w, am, bm, { ..got, is_lt: Bool.True }), "is_lt", "mutant:strict comparison accepts equality")
		witness!(judge(w, am, bm, { ..got, is_gte: Bool.False }), "is_gte", "mutant:non-strict comparison rejects equality")
	} else {
		reversed = if (got.order == Before) After else Before
		witness!(judge(w, am, bm, { ..got, order: reversed }), "order_relative_to", "mutant:order reversed")
		witness!(judge(w, am, bm, { ..got, min: got.max }), "min", "mutant:min returns the larger")
		witness!(judge(w, am, bm, { ..got, is_eq: Bool.True }), "is_eq", "mutant:equality ignores high bits")
	}
	sa = (model.sign)(am)
	sb = (model.sign)(bm)
	if (sa == Negative and sb == Positive) or (sa == Positive and sb == Negative) {
		Star.mark!("${name} signs differ")
		# Comparing the bit patterns as unsigned numbers reverses the order.
		witness!(judge(w, am, bm, { ..got, is_lt: !got.is_lt, is_gt: !got.is_gt }), "is_lt", "mutant:signed compared as unsigned")
	}
	if (model.same)(am, model.lowest) and (model.same)(bm, model.highest) {
		Star.mark!("${name} extremes compared")
	}
	if (model.same)(am, model.zero) {
		Star.mark!("${name} zero")
		witness!(judge(w, am, bm, { ..got, is_zero: Bool.False }), "is_zero", "mutant:zero is not zero")
	}
	if (model.odd)(am) and sa == Negative {
		Star.mark!("${name} negative odd")
		# `rem_by(2) == 1` misses negative odd numbers, whose remainder is -1.
		witness!(judge(w, am, bm, { ..got, is_odd: Bool.False, is_even: Bool.True }), "is_odd", "mutant:odd tested as remainder one")
	}
	witness!(judge(w, am, bm, { ..got, is_even: got.is_odd }), "is_even", "mutant:even is odd")
	magnitude_bits = |x| (model.bit_and)(x, model.highest)
	if model.signed and order != Equal and (model.same)(magnitude_bits(am), magnitude_bits(bm)) {
		Star.mark!("${name} differ only in the sign bit")
		witness!(judge(w, am, bm, { ..got, is_eq: Bool.True }), "is_eq", "mutant:equality ignores the sign bit")
	}
	if model.bits == 128 and !(model.same)(am, model.zero) and (model.same)((model.shr_zf)(am, 64), model.zero) {
		Star.mark!("${name} nonzero within the low limb")
		witness!(judge(w, am, bm, { ..got, is_zero: Bool.True }), "is_zero", "mutant:zero tested on the high limb")
	}

	# Hashing: equal values from different computations meet in a Dict.
	k = of(km)
	round_trip = a.plus_wrap(k).minus_wrap(k)
	double_complement = a.bitwise_xor(k).bitwise_xor(k).bitwise_not().bitwise_not()
	unshifted = b.shl_wrap(0)
	dict = Dict.empty().insert(a, 1.U64).insert(b, 2)
	expected_len = if (order == Equal) 1 else 2
	if dict.len() != expected_len {
		crash "${name} Dict of ${(model.show)(am)} and ${(model.show)(bm)} has ${dict.len().to_str()} entries"
	}
	expected_a = Ok(if (order == Equal) 2.U64 else 1)
	lookup! = |label, key, expected| {
		found = IntModel.none!("Dict.get", || dict.get(key))
		if lookup_verdict(expected, found) != Found {
			crash "${name} to_hash: the ${label} key of ${(model.show)(am)}, ${(model.show)(bm)} gave ${Str.inspect(found)}, expected ${Str.inspect(expected)}"
		}
	}
	lookup!("round trip", round_trip, expected_a)
	lookup!("double complement", double_complement, expected_a)
	lookup!("unshifted", unshifted, Ok(2.U64))
	if lookup_verdict(expected_a, Err(KeyNotFound)) != Missed {
		crash "an inconsistent hash went undetected"
	}
	Star.mark!("mutant:hash inconsistent with equality")
	if order != Equal {
		if lookup_verdict(expected_a, Ok(2)) != WrongEntry {
			crash "a merged entry went undetected"
		}
		Star.mark!("mutant:distinct values share an entry")
		other = (model.add)(am, model.one).value
		if !(model.same)(other, bm) {
			lookup!("absent", of(other), Err(KeyNotFound))
		}
	}
	# The Dict stays alive until here, so no lookup above releases it. Its
	# last use is a lookup that is not measured: the length alone is a number
	# the Dict can hand over early, and a lookup that owns the Dict frees it.
	if lookup_verdict(expected_a, dict.get(a)) != Found {
		crash "${name} to_hash: the original key of ${(model.show)(am)}, ${(model.show)(bm)} was not found"
	}
	if dict.len() != expected_len {
		crash "${name} Dict changed size during lookups"
	}
}

check_signed! : IntModel.Width(t, u, m), Input => {}
	where [t.is_positive : t -> Bool, t.is_negative : t -> Bool]
check_signed! = |w, input| {
	model = w.model
	am = (model.pick)(input.a)
	a = (w.of)(am)
	positive = IntModel.none!("is_positive", || a.is_positive())
	negative = IntModel.none!("is_negative", || a.is_negative())
	sign = (model.sign)(am)
	judge_sign = |p, n| p == (sign == Positive) and n == (sign == Negative)
	if !judge_sign(positive, negative) {
		crash "${model.name} ${(model.show)(am)}: is_positive ${Str.inspect(positive)}, is_negative ${Str.inspect(negative)}"
	}
	if sign == Zero {
		Star.mark!("${model.name} sign of zero")
		if judge_sign(Bool.True, negative) {
			crash "zero reported positive went undetected"
		}
		Star.mark!("mutant:zero is positive")
	}
	if sign == Negative and judge_sign(positive, Bool.False) {
		crash "a missed negative went undetected"
	}
	if sign == Negative {
		Star.mark!("mutant:negative misses the sign bit")
	}
}

## `default`, `highest` and `lowest` against the model.
constants! : IntModel.Width(t, u, m), t, t, t => {}
	where [t.is_eq : t, t -> Bool]
constants! = |w, default, highest, lowest| {
	model = w.model
	if default != (w.of)(model.zero) or highest != (w.of)(model.highest) or lowest != (w.of)(model.lowest) {
		crash "${model.name} constants: default ${Str.inspect(default)}, highest ${Str.inspect(highest)}, lowest ${Str.inspect(lowest)}"
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	check!(IntModel.u8, input)
	check!(IntModel.i8, input)
	check!(IntModel.u16, input)
	check!(IntModel.i16, input)
	check!(IntModel.u32, input)
	check!(IntModel.i32, input)
	check!(IntModel.u64, input)
	check!(IntModel.i64, input)
	check!(IntModel.u128, input)
	check!(IntModel.i128, input)
	check_signed!(IntModel.i8, input)
	check_signed!(IntModel.i16, input)
	check_signed!(IntModel.i32, input)
	check_signed!(IntModel.i64, input)
	check_signed!(IntModel.i128, input)
	constants!(IntModel.u8, IntModel.none!("default", || U8.default()), U8.highest, U8.lowest)
	constants!(IntModel.i8, IntModel.none!("default", || I8.default()), I8.highest, I8.lowest)
	constants!(IntModel.u16, IntModel.none!("default", || U16.default()), U16.highest, U16.lowest)
	constants!(IntModel.i16, IntModel.none!("default", || I16.default()), I16.highest, I16.lowest)
	constants!(IntModel.u32, IntModel.none!("default", || U32.default()), U32.highest, U32.lowest)
	constants!(IntModel.i32, IntModel.none!("default", || I32.default()), I32.highest, I32.lowest)
	constants!(IntModel.u64, IntModel.none!("default", || U64.default()), U64.highest, U64.lowest)
	constants!(IntModel.i64, IntModel.none!("default", || I64.default()), I64.highest, I64.lowest)
	constants!(IntModel.u128, IntModel.none!("default", || U128.default()), U128.highest, U128.lowest)
	constants!(IntModel.i128, IntModel.none!("default", || I128.default()), I128.highest, I128.lowest)
	Fuzz.keep
}

example : Str, IntModel.Pick, IntModel.Pick -> Fuzz.Example(Input)
example = |name, a, b| Fuzz.example({ name, revision: "1", make: || { a, b, k: IntModel.raw_pick(0x0123456789abcdef, 0xfedcba9876543210) } })

goals : List(Str)
goals =
	IntModel.names.join_map(|n| ["${n} equal operands", "${n} extremes compared", "${n} zero"])
		.concat(IntModel.signed_names.join_map(|n| ["${n} signs differ", "${n} negative odd", "${n} sign of zero", "${n} differ only in the sign bit"]))
		.concat(["U128 nonzero within the low limb", "I128 nonzero within the low limb"])
		.concat([
			"mutant:strict comparison accepts equality",
			"mutant:non-strict comparison rejects equality",
			"mutant:order reversed",
			"mutant:min returns the larger",
			"mutant:equality ignores high bits",
			"mutant:signed compared as unsigned",
			"mutant:zero is not zero",
			"mutant:odd tested as remainder one",
			"mutant:even is odd",
			"mutant:hash inconsistent with equality",
			"mutant:distinct values share an entry",
			"mutant:zero is positive",
			"mutant:negative misses the sign bit",
			"mutant:equality ignores the sign bit",
			"mutant:zero tested on the high limb",
		])

target = Fuzz.target_with!({
	examples: [
		example("lowest and highest", IntModel.lowest_pick, IntModel.highest_pick),
		example("highest and lowest", IntModel.highest_pick, IntModel.lowest_pick),
		example("equal extremes", IntModel.lowest_pick, IntModel.lowest_pick),
		example("zero and minus one", IntModel.zero_pick, IntModel.minus_one_pick),
		example("minus one and one", IntModel.minus_one_pick, IntModel.one_pick),
		example("one and minus one", IntModel.one_pick, IntModel.minus_one_pick),
		example("lowest and zero", IntModel.lowest_pick, IntModel.zero_pick),
		example("negative odd", IntModel.small_pick(-3), IntModel.small_pick(3)),
		example("differ in the top limb", IntModel.raw_pick(1, 7), IntModel.raw_pick(2, 7)),
		example("differ in the low limb", IntModel.raw_pick(5, 1), IntModel.raw_pick(5, 2)),
		example("adjacent at the top", IntModel.below_highest_pick, IntModel.highest_pick),
	],
	name: "intCompare",
	generator: { a: IntModel.pick, b: IntModel.pick, k: IntModel.pick }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(goals)
