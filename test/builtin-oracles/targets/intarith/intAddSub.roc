app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import IntModel

## Addition, subtraction, negation, absolute value and absolute difference
## for all ten integer types, in every variant: crashing (`plus`, `minus`,
## `negate`, `abs`), wrapping, overflow test, checked (`_try`) and
## saturating. The reference is the exact result in IntModel (an I128 for
## widths up to 64 bits, two U64 limbs for U128 and I128). Every operation
## must allocate nothing.
##
## A crashing variant is called directly where the reference says the exact
## result fits, and verified to crash in an isolated child process via
## `Star.expect_crash!` where it does not. At the inputs where it would crash,
## the checked, wrapping and saturating variants also pin the boundary.
Input : { a : IntModel.Pick, b : IntModel.Pick }

## What every additive operation returned at one width. A crashing variant
## that was not called is `Err(NotCalled)`.
Sums(t, u) : {
	plus : Try(t, [NotCalled]),
	plus_wrap : t,
	plus_overflows : Bool,
	plus_try : Try(t, [Overflow]),
	plus_saturated : t,
	minus : Try(t, [NotCalled]),
	minus_wrap : t,
	minus_overflows : Bool,
	minus_try : Try(t, [Overflow]),
	minus_saturated : t,
	abs_diff : u,
}

## The negations of a signed width.
Signs(t) : { negate : Try(t, [NotCalled]), abs : Try(t, [NotCalled]), opposite_try : Try(t, [Overflow]) }

saturate : IntModel.Width(t, u, m), IntModel.Exact(m) -> t
saturate = |w, e|
	if e.fits {
		(w.of)(e.value)
	} else if e.above {
		(w.of)(w.model.highest)
	} else {
		(w.of)(w.model.lowest)
	}

checked : IntModel.Width(t, u, m), IntModel.Exact(m) -> Try(t, [Overflow])
checked = |w, e| if (e.fits) Ok((w.of)(e.value)) else Err(Overflow)

crashing : IntModel.Width(t, u, m), IntModel.Exact(m) -> Try(t, [NotCalled])
crashing = |w, e| if (e.fits) Ok((w.of)(e.value)) else Err(NotCalled)

## The names of the contract clauses `got` violates.
judge : IntModel.Width(t, u, m), m, m, Sums(t, u) -> List(Str)
	where [t.is_eq : t, t -> Bool, u.is_eq : u, u -> Bool]
judge = |w, am, bm, got| {
	model = w.model
	sum = (model.add)(am, bm)
	diff = (model.sub)(am, bm)
	[
		("plus", got.plus == crashing(w, sum)),
		("plus_wrap", got.plus_wrap == (w.of)(sum.value)),
		("plus_overflows", got.plus_overflows == !sum.fits),
		("plus_try", got.plus_try == checked(w, sum)),
		("plus_saturated", got.plus_saturated == saturate(w, sum)),
		("minus", got.minus == crashing(w, diff)),
		("minus_wrap", got.minus_wrap == (w.of)(diff.value)),
		("minus_overflows", got.minus_overflows == !diff.fits),
		("minus_try", got.minus_try == checked(w, diff)),
		("minus_saturated", got.minus_saturated == saturate(w, diff)),
		("abs_diff", got.abs_diff == (w.of_u)((model.abs_diff)(am, bm))),
	].keep_if(|(_, ok)| !ok).map(|(label, _)| label)
}

judge_signs : IntModel.Width(t, u, m), m, Signs(t) -> List(Str)
	where [t.is_eq : t, t -> Bool]
judge_signs = |w, am, got| {
	model = w.model
	opposite = (model.sub)(model.zero, am)
	magnitude = if ((model.sign)(am) == Negative) opposite else { value: am, fits: Bool.True, above: Bool.False }
	[
		("negate", got.negate == crashing(w, opposite)),
		("abs", got.abs == crashing(w, magnitude)),
		("opposite_try", got.opposite_try == checked(w, opposite)),
	].keep_if(|(_, ok)| !ok).map(|(label, _)| label)
}

## Require `judge` to reject a faulty observation, then reach its goal.
witness! : List(Str), Str, Str => {}
witness! = |problems, clause, label| {
	if !problems.contains(clause) {
		crash "${label} was not detected by the ${clause} check"
	}
	Star.mark!(label)
}

check! : IntModel.Width(t, u, m), Input => {}
	where [
		t.plus : t, t -> t,
		t.plus_wrap : t, t -> t,
		t.plus_overflows : t, t -> Bool,
		t.plus_try : t, t -> Try(t, [Overflow]),
		t.plus_saturated : t, t -> t,
		t.minus : t, t -> t,
		t.minus_wrap : t, t -> t,
		t.minus_overflows : t, t -> Bool,
		t.minus_try : t, t -> Try(t, [Overflow]),
		t.minus_saturated : t, t -> t,
		t.abs_diff : t, t -> u,
		t.is_eq : t, t -> Bool,
		u.is_eq : u, u -> Bool,
	]
check! = |w, input| {
	model = w.model
	name = model.name
	am = (model.pick)(input.a)
	bm = (model.pick)(input.b)
	a = (w.of)(am)
	b = (w.of)(bm)
	sum = (model.add)(am, bm)
	diff = (model.sub)(am, bm)
	got = {
		plus: if (sum.fits) Ok(IntModel.none!("plus", || a.plus(b))) else Err(NotCalled),
		plus_wrap: IntModel.none!("plus_wrap", || a.plus_wrap(b)),
		plus_overflows: IntModel.none!("plus_overflows", || a.plus_overflows(b)),
		plus_try: IntModel.none!("plus_try", || a.plus_try(b)),
		plus_saturated: IntModel.none!("plus_saturated", || a.plus_saturated(b)),
		minus: if (diff.fits) Ok(IntModel.none!("minus", || a.minus(b))) else Err(NotCalled),
		minus_wrap: IntModel.none!("minus_wrap", || a.minus_wrap(b)),
		minus_overflows: IntModel.none!("minus_overflows", || a.minus_overflows(b)),
		minus_try: IntModel.none!("minus_try", || a.minus_try(b)),
		minus_saturated: IntModel.none!("minus_saturated", || a.minus_saturated(b)),
		abs_diff: IntModel.none!("abs_diff", || a.abs_diff(b)),
	}
	problems = judge(w, am, bm, got)
	if !problems.is_empty() {
		crash "${name} ${(model.show)(am)}, ${(model.show)(bm)}: wrong ${Str.inspect(problems)} in ${Str.inspect(got)}"
	}

	if !sum.fits {
		Star.expect_crash!("${name} plus overflow", || a.plus(b))
		Star.mark!("${name} plus overflows ${if (sum.above) "above" else "below"}")
		witness!(judge(w, am, bm, { ..got, plus_saturated: got.plus_wrap }), "plus_saturated", "mutant:saturate by wrapping")
		witness!(judge(w, am, bm, { ..got, plus_try: Ok(got.plus_wrap) }), "plus_try", "mutant:try ignores overflow")
		wrong_way = if (sum.above) model.lowest else model.highest
		witness!(judge(w, am, bm, { ..got, plus_saturated: (w.of)(wrong_way) }), "plus_saturated", "mutant:saturate toward the wrong bound")
	} else if (model.same)(sum.value, model.highest) {
		Star.mark!("${name} plus reaches highest")
		witness!(judge(w, am, bm, { ..got, plus_overflows: Bool.True, plus_try: Err(Overflow) }), "plus_try", "mutant:overflow one early at highest")
	}
	if !diff.fits {
		Star.expect_crash!("${name} minus overflow", || a.minus(b))
		Star.mark!("${name} minus overflows ${if (diff.above) "above" else "below"}")
		witness!(judge(w, am, bm, { ..got, minus_saturated: got.minus_wrap }), "minus_saturated", "mutant:minus saturates by wrapping")
		witness!(judge(w, am, bm, { ..got, minus_try: Ok(got.minus_wrap) }), "minus_try", "mutant:minus try ignores overflow")
	} else if (model.same)(diff.value, model.lowest) {
		Star.mark!("${name} minus reaches lowest")
		witness!(judge(w, am, bm, { ..got, minus_overflows: Bool.True }), "minus_overflows", "mutant:minus overflows one early at lowest")
	}
	witness!(judge(w, am, bm, { ..got, plus_overflows: !got.plus_overflows }), "plus_overflows", "mutant:overflow flag inverted")
	if model.signed and sum.fits and (model.sign)(am) == Negative and (model.sign)(bm) == Negative {
		Star.mark!("${name} negatives sum without overflow")
		# Two negatives always carry out of the top bit as unsigned values.
		witness!(judge(w, am, bm, { ..got, plus_overflows: Bool.True }), "plus_overflows", "mutant:signed overflow from the unsigned carry")
	}
	swapped = (model.sub)(bm, am)
	if !(model.same)(swapped.value, diff.value) {
		witness!(judge(w, am, bm, { ..got, minus_wrap: (w.of)(swapped.value) }), "minus_wrap", "mutant:minus swaps operands")
	}
	if (model.same)((model.abs_diff)(am, bm), (model.abs_diff)(model.highest, model.lowest)) {
		Star.mark!("${name} abs_diff spans the width")
		# Taking |a - b| in the signed width wraps the span to minus one.
		witness!(judge(w, am, bm, { ..got, abs_diff: (w.of_u)(model.one) }), "abs_diff", "mutant:abs_diff of the wrapped difference")
	}
}

check_signed! : IntModel.Width(t, u, m), Input => {}
	where [
		t.negate : t -> t,
		t.abs : t -> t,
		t.minus_try : t, t -> Try(t, [Overflow]),
		t.is_eq : t, t -> Bool,
	]
check_signed! = |w, input| {
	model = w.model
	name = model.name
	am = (model.pick)(input.a)
	a = (w.of)(am)
	zero = (w.of)(model.zero)
	opposite = (model.sub)(model.zero, am)
	negative = (model.sign)(am) == Negative
	got = {
		negate: if (opposite.fits) Ok(IntModel.none!("negate", || a.negate())) else Err(NotCalled),
		abs: if (opposite.fits or !negative) Ok(IntModel.none!("abs", || a.abs())) else Err(NotCalled),
		opposite_try: IntModel.none!("opposite_try", || zero.minus_try(a)),
	}
	problems = judge_signs(w, am, got)
	if !problems.is_empty() {
		crash "${name} ${(model.show)(am)}: wrong ${Str.inspect(problems)} in ${Str.inspect(got)}"
	}
	if !opposite.fits {
		Star.expect_crash!("${name} negate overflow", || a.negate())
		Star.expect_crash!("${name} abs overflow", || a.abs())
		Star.mark!("${name} negate lowest")
	}
	if opposite.fits and (model.same)(opposite.value, model.highest) {
		Star.mark!("${name} negate to highest")
	}
	if negative and opposite.fits {
		witness!(judge_signs(w, am, { ..got, abs: Ok(a) }), "abs", "mutant:abs keeps the sign")
		witness!(judge_signs(w, am, { ..got, negate: Ok(a) }), "negate", "mutant:negate is the identity")
	}
	if (model.sign)(am) == Positive {
		witness!(judge_signs(w, am, { ..got, abs: Ok((w.of)(opposite.value)) }), "abs", "mutant:abs negates positives")
	}
	low_limb = (model.bit_and)(am, (model.sub)((model.power)(64), model.one).value)
	if model.bits == 128 and negative and opposite.fits and (model.same)(low_limb, model.zero) {
		Star.mark!("${name} negative with a zero low limb")
		# Negating limb by limb without the borrow leaves the high limb one too large.
		witness!(judge_signs(w, am, { ..got, abs: Ok((w.of)((model.add)(opposite.value, (model.power)(64)).value)) }), "abs", "mutant:abs loses the borrow between limbs")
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
	Fuzz.keep
}

example : Str, IntModel.Pick, IntModel.Pick -> Fuzz.Example(Input)
example = |name, a, b| Fuzz.example({ name, revision: "1", make: || { a, b } })

goals : List(Str)
goals =
	IntModel.names.join_map(|n| ["${n} plus overflows above", "${n} plus reaches highest", "${n} minus overflows below", "${n} minus reaches lowest", "${n} abs_diff spans the width"])
		.concat(IntModel.signed_names.join_map(|n| ["${n} plus overflows below", "${n} minus overflows above", "${n} negate lowest", "${n} negate to highest", "${n} negatives sum without overflow"]))
		.concat(["I128 negative with a zero low limb"])
		.concat([
			"mutant:saturate by wrapping",
			"mutant:try ignores overflow",
			"mutant:saturate toward the wrong bound",
			"mutant:overflow one early at highest",
			"mutant:minus saturates by wrapping",
			"mutant:minus try ignores overflow",
			"mutant:minus overflows one early at lowest",
			"mutant:overflow flag inverted",
			"mutant:minus swaps operands",
			"mutant:abs_diff of the wrapped difference",
			"mutant:abs keeps the sign",
			"mutant:negate is the identity",
			"mutant:abs negates positives",
			"mutant:signed overflow from the unsigned carry",
			"mutant:abs loses the borrow between limbs",
		])

target = Fuzz.target_with!({
	examples: [
		example("highest plus one", IntModel.highest_pick, IntModel.one_pick),
		example("below highest plus one", IntModel.below_highest_pick, IntModel.one_pick),
		example("lowest minus one", IntModel.lowest_pick, IntModel.one_pick),
		example("above lowest minus one", IntModel.above_lowest_pick, IntModel.one_pick),
		example("lowest plus minus one", IntModel.lowest_pick, IntModel.minus_one_pick),
		example("highest minus minus one", IntModel.highest_pick, IntModel.minus_one_pick),
		example("lowest and highest", IntModel.lowest_pick, IntModel.highest_pick),
		example("highest and lowest", IntModel.highest_pick, IntModel.lowest_pick),
		example("zero and lowest", IntModel.zero_pick, IntModel.lowest_pick),
		example("above lowest and zero", IntModel.above_lowest_pick, IntModel.zero_pick),
		example("highest plus highest", IntModel.highest_pick, IntModel.highest_pick),
		example("lowest plus lowest", IntModel.lowest_pick, IntModel.lowest_pick),
		example("limb carry", IntModel.power_pick(64, -1), IntModel.one_pick),
		example("limb borrow", IntModel.power_pick(64, 0), IntModel.minus_one_pick),
		example("small negatives", IntModel.small_pick(-7), IntModel.small_pick(5)),
		example("two negatives", IntModel.small_pick(-7), IntModel.small_pick(-9)),
		example("minus two to the sixty-fourth", { kind: 14, bit: 64, hi: 0, lo: 0 }, IntModel.one_pick),
		example("random", IntModel.raw_pick(0x9e3779b97f4a7c15, 0xbf58476d1ce4e5b9), IntModel.masked_pick(100, 0x94d049bb133111eb, 0x2545f4914f6cdd1d)),
	],
	name: "intAddSub",
	generator: { a: IntModel.pick, b: IntModel.pick }.Fuzz,
	test!,
	show: Str.inspect,
}).with_goals(goals)
