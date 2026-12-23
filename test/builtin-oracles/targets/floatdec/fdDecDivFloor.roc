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

## `Dec.div_floor_by(a, b)` is the largest whole number not above the exact
## ratio a / b. The builtin crashes when b is zero or when the quotient to 18
## places overflows, so the model's answer is only requested when both the
## quotient and the floor fit.
Verdict : [Correct, WrongFloor, Allocated]

judge : Try(I128, _), Dec, U64 -> Verdict
judge = |expected, actual, allocations|
	if allocations != 0 {
		Allocated
	} else {
		match expected {
			Ok(attos) => if (Dec.to_attos(actual) == attos) Correct else WrongFloor
			Err(_) => WrongFloor
		}
	}

mutant! : Str, Try(I128, _), Dec, Verdict => {}
mutant! = |goal, expected, faulty, verdict| {
	if judge(expected, faulty, 0) != verdict {
		crash "${goal} went undetected"
	}
	Star.mark!(goal)
}

test! : Input => Fuzz.Outcome
test! = |input| {
	(x, y) = pair(input)
	a = Dec.from_attos(x)
	b = Dec.from_attos(y)
	expected = DecModel.whole_quotient(x, y, Floor)
	runs = match (DecModel.quotient(x, y), expected) {
		(Ok(_), Ok(_)) => Bool.True
		_ => Bool.False
	}
	if !runs {
		_ = Star.measure!("floor skipped", || a)
		Star.mark!("floor skipped")
		return Fuzz.keep
	}
	live = Star.live_alloc_count!()
	{ value: floored, stats } = Star.measure!("div_floor_by", || Dec.div_floor_by(a, b))
	if Star.live_alloc_count!() != live {
		crash "Dec.div_floor_by left a live allocation"
	}
	verdict = judge(expected, floored, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes))
	if verdict != Correct {
		crash "Dec.div_floor_by ${Str.inspect(verdict)} for ${Str.inspect((a, b))}: expected ${Str.inspect(expected)}, got ${Str.inspect(floored)}"
	}

	if a == -7.5 and b == 2 {
		Star.mark!("negative fraction")
		mutant!("mutant:truncates", expected, -3, WrongFloor)
	}
	if a == 7.5 and b == 2 {
		Star.mark!("positive fraction")
		mutant!("mutant:rounds-up", expected, 4, WrongFloor)
	}
	if a == -6 and b == 2 {
		Star.mark!("negative exact")
		mutant!("mutant:always-subtracts", expected, -4, WrongFloor)
	}
	if a == 7.5 and b == -2 {
		Star.mark!("negative divisor")
		mutant!("mutant:ignores-divisor-sign", expected, 3, WrongFloor)
	}
	if x == -20_000_000_000_000_000_001 and b == 10 {
		Star.mark!("fraction beyond 18 places")
		mutant!("mutant:floors-truncated-quotient", expected, -2, WrongFloor)
	}
	if judge(expected, floored, 1) != Allocated {
		crash "a heap allocation went undetected"
	}
	Star.mark!("mutant:allocates")
	Fuzz.keep
}

sample : I128, I128 -> Input
sample = |x, y| {
	piece = |raw| { kind: 1, hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap() }
	Input.{ a: piece(x), b: piece(y), relation: 0, nudge: 0 }
}

whole : I128 -> I128
whole = |n| n * DecModel.scale_i

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "negative-fraction", revision: "1", make: || sample(-7_500_000_000_000_000_000, whole(2)) }),
		Fuzz.example({ name: "positive-fraction", revision: "1", make: || sample(7_500_000_000_000_000_000, whole(2)) }),
		Fuzz.example({ name: "negative-exact", revision: "1", make: || sample(whole(-6), whole(2)) }),
		Fuzz.example({ name: "negative-divisor", revision: "1", make: || sample(7_500_000_000_000_000_000, whole(-2)) }),
		# -20.000000000000000001 / 10 = -2.0000000000000000001: the fraction
		# lies beyond 18 places, so the floor is -3.
		Fuzz.example({ name: "fraction-beyond-18-places", revision: "1", make: || sample(-20_000_000_000_000_000_001, whole(10)) }),
		Fuzz.example({ name: "positive-fraction-beyond-18-places", revision: "1", make: || sample(20_000_000_000_000_000_001, whole(10)) }),
		Fuzz.example({ name: "negative-one-atto-over-ten", revision: "1", make: || sample(-1, whole(10)) }),
		Fuzz.example({ name: "divide-by-zero", revision: "1", make: || sample(whole(5), 0) }),
	],
	name: "fdDecDivFloor",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| {
		(x, y) = pair(input)
		Str.inspect({ a: Dec.from_attos(x), b: Dec.from_attos(y) })
	},
}).with_goals([
	"div_floor_by",
	"floor skipped",
	"negative fraction",
	"positive fraction",
	"negative exact",
	"negative divisor",
	"fraction beyond 18 places",
	"mutant:truncates",
	"mutant:rounds-up",
	"mutant:always-subtracts",
	"mutant:ignores-divisor-sign",
	"mutant:floors-truncated-quotient",
	"mutant:allocates",
])
