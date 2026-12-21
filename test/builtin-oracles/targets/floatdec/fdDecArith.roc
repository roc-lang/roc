app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import DecModel
import OraclePolicy

## Two composed values and a relation that often ties the second to the
## first (see `DecModel.related`).
Input := { a : DecModel.Piece, b : DecModel.Piece, relation : U8, nudge : I8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			a: DecModel.piece,
			b: DecModel.piece,
			relation: Fuzz.u8_in(0, 7),
			nudge: Fuzz.i8,
		}.Fuzz
	}
}

pair : Input -> (I128, I128)
pair = |{ a, b, relation, nudge }| DecModel.related(a, b, relation, nudge)

Expected : {
	sum : Try(I128, [Overflow]),
	difference : Try(I128, [Overflow]),
	product : Try(I128, [Overflow]),
	quotient : Try(I128, [Overflow, DivByZero]),
	whole : Try(I128, [Overflow, DivByZero]),
	remainder : Try(I128, [DivByZero]),
	distance : Try(I128, [Overflow]),
}

expect_for : I128, I128 -> Expected
expect_for = |x, y| {
	difference = DecModel.difference(x, y)
	{
		sum: DecModel.sum(x, y),
		difference,
		product: DecModel.product(x, y),
		quotient: DecModel.quotient(x, y),
		# The builtin divides to 18 places first and crashes when that
		# quotient overflows, even though its whole part would fit.
		whole: match DecModel.quotient(x, y) {
			Ok(_) => DecModel.whole_quotient(x, y, Trunc)
			Err(e) => Err(e)
		},
		remainder: DecModel.remainder(x, y),
		# A difference outside the range has magnitude 2^127 or more.
		distance: match difference {
			Ok(d) => if (d == I128.lowest) Err(Overflow) else Ok(if (d < 0) 0 - d else d)
			Err(Overflow) => Err(Overflow)
		},
	}
}

## What the builtins returned. Operations that crash by contract run only
## when the model says the result fits; `Skipped` records that they did not.
Observed : {
	plus : Try(Dec, [Skipped]),
	plus_try : Try(Dec, [Overflow]),
	plus_saturated : Dec,
	minus : Try(Dec, [Skipped]),
	minus_try : Try(Dec, [Overflow]),
	minus_saturated : Dec,
	times : Try(Dec, [Skipped]),
	times_saturated : Dec,
	div_by : Try(Dec, [Skipped]),
	div_trunc_by : Try(Dec, [Skipped]),
	rem_by : Try(Dec, [Skipped]),
	abs_diff : Try(Dec, [Skipped]),
	negate : Try(Dec, [Skipped]),
	abs : Try(Dec, [Skipped]),
}

fits : Try(I128, _) -> Bool
fits = |result|
	match result {
		Ok(_) => Bool.True
		Err(_) => Bool.False
	}

## Only the builtins run here; every guard was decided by the model first.
observe : Dec, Dec, { sum : Bool, difference : Bool, product : Bool, quotient : Bool, whole : Bool, remainder : Bool, distance : Bool, negate : Bool } -> Observed
observe = |a, b, run| {
	plus: if (run.sum) Ok(Dec.plus(a, b)) else Err(Skipped),
	plus_try: Dec.plus_try(a, b),
	plus_saturated: Dec.plus_saturated(a, b),
	minus: if (run.difference) Ok(Dec.minus(a, b)) else Err(Skipped),
	minus_try: Dec.minus_try(a, b),
	minus_saturated: Dec.minus_saturated(a, b),
	times: if (run.product) Ok(Dec.times(a, b)) else Err(Skipped),
	times_saturated: Dec.times_saturated(a, b),
	div_by: if (run.quotient) Ok(Dec.div_by(a, b)) else Err(Skipped),
	div_trunc_by: if (run.whole) Ok(Dec.div_trunc_by(a, b)) else Err(Skipped),
	rem_by: if (run.remainder) Ok(Dec.rem_by(a, b)) else Err(Skipped),
	abs_diff: if (run.distance) Ok(Dec.abs_diff(a, b)) else Err(Skipped),
	negate: if (run.negate) Ok(Dec.negate(a)) else Err(Skipped),
	abs: if (run.negate) Ok(Dec.abs(a)) else Err(Skipped),
}

Failure : [
	Correct,
	WrongPlus,
	WrongPlusTry,
	WrongPlusSaturated,
	WrongMinus,
	WrongMinusTry,
	WrongMinusSaturated,
	WrongTimes,
	WrongTimesSaturated,
	WrongDiv,
	WrongDivTrunc,
	WrongRem,
	WrongAbsDiff,
	WrongNegate,
	WrongAbs,
	Allocated,
]

same : Try(Dec, _), Try(I128, _) -> Bool
same = |actual, expected|
	match (actual, expected) {
		(Ok(value), Ok(attos)) => Dec.to_attos(value) == attos
		(Err(_), Err(_)) => Bool.True
		_ => Bool.False
	}

checked : Try(Dec, [Overflow]), Try(I128, [Overflow]) -> Bool
checked = |actual, expected|
	match (actual, expected) {
		(Ok(value), Ok(attos)) => Dec.to_attos(value) == attos
		(Err(Overflow), Err(Overflow)) => Bool.True
		_ => Bool.False
	}

## Compare every observation with the model, in a fixed order so a fault in
## one operation names that operation.
judge : I128, I128, Expected, Observed, U64 -> Failure
judge = |x, y, e, o, allocations| {
	product_negative = (x < 0) != (y < 0)
	sum_negative = y < 0
	difference_negative = y > 0
	if allocations != 0 {
		Allocated
	} else if !same(o.plus, e.sum) {
		WrongPlus
	} else if !checked(o.plus_try, e.sum) {
		WrongPlusTry
	} else if Dec.to_attos(o.plus_saturated) != DecModel.saturate(e.sum, sum_negative) {
		WrongPlusSaturated
	} else if !same(o.minus, e.difference) {
		WrongMinus
	} else if !checked(o.minus_try, e.difference) {
		WrongMinusTry
	} else if Dec.to_attos(o.minus_saturated) != DecModel.saturate(e.difference, difference_negative) {
		WrongMinusSaturated
	} else if !same(o.times, e.product) {
		WrongTimes
	} else if Dec.to_attos(o.times_saturated) != DecModel.saturate(e.product, product_negative) {
		WrongTimesSaturated
	} else if !same(o.div_by, e.quotient) {
		WrongDiv
	} else if !same(o.div_trunc_by, e.whole) {
		WrongDivTrunc
	} else if !same(o.rem_by, e.remainder) {
		WrongRem
	} else if !same(o.abs_diff, e.distance) {
		WrongAbsDiff
	} else if !same(o.negate, if (x == I128.lowest) Err(Overflow) else Ok(0 - x)) {
		WrongNegate
	} else if !same(o.abs, if (x == I128.lowest) Err(Overflow) else Ok(if (x < 0) 0 - x else x)) {
		WrongAbs
	} else {
		Correct
	}
}

dec : I128 -> Dec
dec = |a| Dec.from_attos(a)

## Inject one fault into a passing observation and require the judge to
## name the faulty operation.
mutant! : Str, I128, I128, Expected, Observed, Failure => {}
mutant! = |goal, x, y, e, faulty, failure| {
	if judge(x, y, e, faulty, 0) != failure {
		crash "${goal} went undetected for ${Str.inspect((dec(x), dec(y)))}"
	}
	Star.mark!(goal)
}

witness! : I128, I128, Expected, Observed => {}
witness! = |x, y, e, o| {
	a = dec(x)
	b = dec(y)
	if a == Dec.highest and y == 1 {
		Star.mark!("sum overflow")
		mutant!("mutant:plus-try-wraps", x, y, e, { ..o, plus_try: Ok(Dec.lowest) }, WrongPlusTry)
		mutant!("mutant:plus-saturates-low", x, y, e, { ..o, plus_saturated: Dec.lowest }, WrongPlusSaturated)
	}
	if a == Dec.lowest and y == 1 {
		Star.mark!("difference overflow")
		mutant!("mutant:minus-saturates-high", x, y, e, { ..o, minus_saturated: Dec.highest }, WrongMinusSaturated)
		mutant!("mutant:minus-try-wraps", x, y, e, { ..o, minus_try: Ok(Dec.highest) }, WrongMinusTry)
	}
	if a == 1 and b == 3 {
		Star.mark!("small difference")
		mutant!("mutant:minus-swapped", x, y, e, { ..o, minus: Ok(2) }, WrongMinus)
		mutant!("mutant:plus-drops-atto", x, y, e, { ..o, plus: Ok(dec(4 * DecModel.scale_i - 1)) }, WrongPlus)
	}
	# 3 attos times 0.5 is 1.5 attos: truncation gives 1, rounding 2.
	if x == 3 and b == 0.5 {
		Star.mark!("sub-atto product")
		mutant!("mutant:times-rounds", x, y, e, { ..o, times: Ok(dec(2)) }, WrongTimes)
	}
	# Toward zero, not toward negative infinity.
	if x == -3 and b == 0.5 {
		Star.mark!("negative sub-atto product")
		mutant!("mutant:times-floors", x, y, e, { ..o, times: Ok(dec(-2)) }, WrongTimes)
		mutant!("mutant:times-saturated-floors", x, y, e, { ..o, times_saturated: dec(-2) }, WrongTimesSaturated)
	}
	if a == Dec.highest and b == 2 {
		Star.mark!("product overflow")
		mutant!("mutant:times-saturates-low", x, y, e, { ..o, times_saturated: Dec.lowest }, WrongTimesSaturated)
	}
	# The positive product of two negative bounds saturates high.
	if a == Dec.lowest and b == -1 {
		Star.mark!("negative product overflow")
		mutant!("mutant:times-saturates-by-first-sign", x, y, e, { ..o, times_saturated: Dec.lowest }, WrongTimesSaturated)
	}
	if a == 2 and b == 3 {
		Star.mark!("repeating quotient")
		mutant!("mutant:div-rounds", x, y, e, { ..o, div_by: Ok(dec(666_666_666_666_666_667)) }, WrongDiv)
	}
	if a == -1 and b == 3 {
		Star.mark!("negative repeating quotient")
		mutant!("mutant:div-floors", x, y, e, { ..o, div_by: Ok(dec(-333_333_333_333_333_334)) }, WrongDiv)
	}
	if a == -7.5 and b == 2 {
		Star.mark!("negative fraction")
		mutant!("mutant:rem-sign-of-divisor", x, y, e, { ..o, rem_by: Ok(0.5) }, WrongRem)
		mutant!("mutant:div-trunc-floors", x, y, e, { ..o, div_trunc_by: Ok(-4) }, WrongDivTrunc)
	}
	if a == 2.5 and b == 5 {
		Star.mark!("ordered distance")
		mutant!("mutant:abs-diff-signed", x, y, e, { ..o, abs_diff: Ok(-2.5) }, WrongAbsDiff)
	}
	if a == Dec.highest and b == -1 {
		Star.mark!("distance at the bound")
		mutant!("mutant:abs-diff-wraps", x, y, e, { ..o, abs_diff: Ok(dec(I128.lowest)) }, WrongAbsDiff)
	}
	if a == Dec.lowest + dec(1) {
		Star.mark!("negate below the bound")
		mutant!("mutant:negate-noop", x, y, e, { ..o, negate: Ok(a) }, WrongNegate)
		mutant!("mutant:abs-noop", x, y, e, { ..o, abs: Ok(a) }, WrongAbs)
	}
	if x == 0 and y == 0 {
		Star.mark!("zeros")
	}
	if judge(x, y, e, o, 1) != Allocated {
		crash "a heap allocation went undetected"
	}
	Star.mark!("mutant:allocates")
}

## Every arithmetic operation must match the exact model, the crashing forms
## must agree with the `_try` forms whenever the model says the result fits,
## and nothing allocates.
test! : Input => Fuzz.Outcome
test! = |input| {
	(x, y) = pair(input)
	a = dec(x)
	b = dec(y)
	e = expect_for(x, y)
	run = {
		sum: fits(e.sum),
		difference: fits(e.difference),
		product: fits(e.product),
		quotient: fits(e.quotient),
		whole: fits(e.whole),
		remainder: fits(e.remainder),
		distance: fits(e.distance),
		negate: x != I128.lowest,
	}
	live = Star.live_alloc_count!()
	{ value: o, stats } = Star.measure!("arithmetic", || observe(a, b, run))
	if Star.live_alloc_count!() != live {
		crash "Dec arithmetic left a live allocation"
	}
	failure = judge(x, y, e, o, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes))
	if failure != Correct {
		crash "Dec arithmetic ${Str.inspect(failure)} for ${Str.inspect((a, b))}: ${Str.inspect(o)}"
	}
	if !run.sum {
		Star.mark!("sum skipped")
	}
	if !run.product {
		Star.mark!("product skipped")
	}
	if !run.quotient {
		Star.mark!("quotient skipped")
	}
	witness!(x, y, e, o)
	Fuzz.keep
}

sample : Dec, Dec -> Input
sample = |a, b| {
	piece = |d| {
		raw = Dec.to_attos(d)
		{ kind: 1, hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap() }
	}
	Input.{ a: piece(a), b: piece(b), relation: 0, nudge: 0 }
}

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "zeros", revision: "1", make: || sample(0, 0) }),
		Fuzz.example({ name: "sum-overflow", revision: "1", make: || sample(Dec.highest, dec(1)) }),
		Fuzz.example({ name: "difference-overflow", revision: "1", make: || sample(Dec.lowest, dec(1)) }),
		Fuzz.example({ name: "small-difference", revision: "1", make: || sample(1, 3) }),
		Fuzz.example({ name: "sub-atto-product", revision: "1", make: || sample(dec(3), 0.5) }),
		Fuzz.example({ name: "negative-sub-atto-product", revision: "1", make: || sample(dec(-3), 0.5) }),
		Fuzz.example({ name: "product-overflow", revision: "1", make: || sample(Dec.highest, 2) }),
		Fuzz.example({ name: "negative-product-overflow", revision: "1", make: || sample(Dec.lowest, -1) }),
		Fuzz.example({ name: "repeating-quotient", revision: "1", make: || sample(2, 3) }),
		Fuzz.example({ name: "negative-repeating-quotient", revision: "1", make: || sample(-1, 3) }),
		Fuzz.example({ name: "negative-fraction", revision: "1", make: || sample(-7.5, 2) }),
		Fuzz.example({ name: "ordered-distance", revision: "1", make: || sample(2.5, 5) }),
		Fuzz.example({ name: "distance-at-bound", revision: "1", make: || sample(Dec.highest, -1) }),
		Fuzz.example({ name: "negate-below-bound", revision: "1", make: || sample(Dec.lowest + dec(1), 0) }),
		# The remainder of the lowest value by minus one atto is zero, even
		# though the matching quotient overflows.
		Fuzz.example({ name: "lowest-rem-minus-atto", revision: "1", make: || sample(Dec.lowest, dec(-1)) }),
		Fuzz.example({ name: "divide-by-zero", revision: "1", make: || sample(5, 0) }),
		# 0 - Dec.lowest overflows, although 0 + (-Dec.lowest wrapped) does not.
		Fuzz.example({ name: "minus-lowest", revision: "1", make: || sample(0, Dec.lowest) }),
		Fuzz.example({ name: "negative-saturated-product", revision: "1", make: || sample(Dec.highest, -2) }),
	],
	name: "fdDecArith",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| {
		(x, y) = pair(input)
		Str.inspect({ a: dec(x), b: dec(y) })
	},
}).with_goals([
	"arithmetic",
	"zeros",
	"sum overflow",
	"difference overflow",
	"small difference",
	"sub-atto product",
	"negative sub-atto product",
	"product overflow",
	"negative product overflow",
	"repeating quotient",
	"negative repeating quotient",
	"negative fraction",
	"ordered distance",
	"distance at the bound",
	"negate below the bound",
	"sum skipped",
	"product skipped",
	"quotient skipped",
	"mutant:plus-try-wraps",
	"mutant:plus-saturates-low",
	"mutant:minus-saturates-high",
	"mutant:minus-try-wraps",
	"mutant:minus-swapped",
	"mutant:plus-drops-atto",
	"mutant:times-rounds",
	"mutant:times-floors",
	"mutant:times-saturated-floors",
	"mutant:times-saturates-low",
	"mutant:times-saturates-by-first-sign",
	"mutant:div-rounds",
	"mutant:div-floors",
	"mutant:rem-sign-of-divisor",
	"mutant:div-trunc-floors",
	"mutant:abs-diff-signed",
	"mutant:abs-diff-wraps",
	"mutant:negate-noop",
	"mutant:abs-noop",
	"mutant:allocates",
])
