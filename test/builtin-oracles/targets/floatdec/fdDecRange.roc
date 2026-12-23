app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import DecModel
import DecRangeModel
import OraclePolicy

## A lower bound, a step and a member count from which `DecRangeModel`
## places the upper bound, plus an independent upper bound and the
## constructor to use.
Input := { lower : DecModel.Piece, upper : DecModel.Piece, step : DecModel.Piece, step_mode : U8, count : U16, offset : U8, shape : U8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			lower: DecModel.piece,
			upper: DecModel.piece,
			step: DecModel.piece,
			step_mode: Fuzz.u8_in(0, 4),
			count: Fuzz.u16,
			offset: Fuzz.u8_in(0, 5),
			shape: Fuzz.u8_in(0, 7),
		}.Fuzz
	}
}

case_of : Input -> DecRangeModel.Case
case_of = |input| DecRangeModel.case_of({ lower: input.lower, upper: input.upper, step: input.step, step_mode: input.step_mode, count: input.count, offset: input.offset, shape: input.shape })

## Ranges longer than this are checked on their first members.
limit : U64
limit = 512

dec : I128 -> Dec
dec = |attos| Dec.from_attos(attos)

## Every public way to iterate a `Dec` range.
iterator : DecRangeModel.Case -> Iter(Dec)
iterator = |c| {
	l = dec(c.lower)
	u = dec(c.upper)
	s = dec(c.step)
	stepped = |range| if (c.stepped) range.step_by(s) else range
	match c.shape {
		ExclusiveTo => stepped(Dec.range_exclusive_to(l, u)).iter()
		InclusiveTo => stepped(Dec.range_inclusive_to(l, u)).iter()
		ExclusiveFrom => stepped(Dec.range_exclusive_from(u, l)).iter()
		InclusiveFrom => stepped(Dec.range_inclusive_from(u, l)).iter()
		To => Dec.to(l, u)
		Until => Dec.until(l, u)
		Direct(bound, direction) => Dec.range_iter(l, u, s, bound, direction, Dec.range_len_if_known(l, u, s, bound))
	}
}

## Walk the members against the model without building a list: the number
## seen and the index of the first disagreement.
walk : Iter(Dec), List(I128) -> { seen : U64, mismatch : U64 }
walk = |members, expected|
	members.fold(
		{ seen: 0, mismatch: U64.highest },
		|state, item| {
			wrong = expected.get(state.seen) != Ok(Dec.to_attos(item))
			{ seen: state.seen + 1, mismatch: if (wrong and state.mismatch == U64.highest) state.seen else state.mismatch }
		},
	)

collect : Iter(Dec) -> List(I128)
collect = |members| members.fold([], |items, item| items.append(Dec.to_attos(item)))

Verdict : [Correct, WrongCount, WrongMembers, Allocated]

judge : List(I128), List(I128), U64 -> Verdict
judge = |expected, items, allocations|
	if allocations != 0 {
		Allocated
	} else if items.len() != expected.len() {
		WrongCount
	} else if items != expected {
		WrongMembers
	} else {
		Correct
	}

mutant! : Str, List(I128), List(I128), Verdict => {}
mutant! = |goal, expected, faulty, verdict| {
	if judge(expected, faulty, 0) != verdict {
		crash "${goal} went undetected"
	}
	Star.mark!(goal)
}

whole : I128 -> I128
whole = |n| n * DecModel.scale_i

witness! : DecRangeModel.Case, List(I128) => {}
witness! = |c, items| {
	if c.lower == 0 and c.upper == whole(3) and c.step == whole(1) {
		match c.shape {
			ExclusiveTo => {
				Star.mark!("exclusive on a member")
				mutant!("mutant:exclusive-includes-upper", items, items.append(whole(3)), WrongCount)
				mutant!("mutant:skips-lower", items, items.drop_first(1), WrongCount)
			}
			InclusiveTo => {
				Star.mark!("inclusive on a member")
				mutant!("mutant:inclusive-drops-upper", items, items.drop_last(1), WrongCount)
			}
			_ => {}
		}
	}
	# Members anchored at lower = 0.5 by 0.7: 0.5, 1.2, 1.9, 2.6, 3.3.
	if c.shape == ExclusiveFrom and c.lower == 500_000_000_000_000_000 and c.upper == 3_500_000_000_000_000_000 and c.step == 700_000_000_000_000_000 and items.len() >= 2 {
		Star.mark!("from anchored at lower")
		anchored_at_upper = [2.8, 2.1, 1.4, 0.7].map(Dec.to_attos)
		mutant!("mutant:from-anchored-at-upper", items, anchored_at_upper, WrongCount)
		mutant!("mutant:from-ascending", items, items.rev(), WrongMembers)
	}
	if c.lower == Dec.to_attos(Dec.highest - 1.5) and c.upper == I128.highest {
		Star.mark!("stops before overflow")
		mutant!("mutant:wraps-past-highest", items, items.append(c.lower.plus_wrap(whole(2))), WrongCount)
	}
	if c.step == 0 and c.shape == InclusiveTo {
		Star.mark!("zero step")
		mutant!("mutant:zero-step-yields-lower", items, [c.lower], WrongCount)
	}
	if c.shape == Until and c.upper == I128.highest {
		Star.mark!("until at the top")
		mutant!("mutant:until-includes-end", items, items.append(I128.highest), WrongCount)
	}
	if c.shape == Direct(Inclusive, From) and c.lower == whole(-2) and c.step > 0 and c.upper >= c.lower {
		Star.mark!("direct from")
		mutant!("mutant:direct-from-empty", items, [], WrongCount)
	}
}

## Iteration must produce exactly the model's members in order, building
## and walking the iterator allocates nothing, and the walk agrees with a
## collected copy.
test! : Input => Fuzz.Outcome
test! = |input| {
	c = case_of(input)
	expected = DecRangeModel.prefix(c, limit)
	live = Star.live_alloc_count!()
	{ value: walked, stats } = Star.measure!("iterate", || walk(iterator(c).take_first(limit), expected))
	if Star.live_alloc_count!() != live {
		crash "Dec range iteration left a live allocation"
	}
	items = collect(iterator(c).take_first(limit))
	verdict = judge(expected, items, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes))
	if verdict != Correct or walked.seen != items.len() or walked.mismatch != U64.highest {
		crash "Dec range ${Str.inspect(verdict)} for ${Str.inspect(c)}: expected ${Str.inspect(expected.map(dec))}, got ${Str.inspect(items.map(dec))}, walk ${Str.inspect(walked)}"
	}
	if items.is_empty() {
		Star.mark!("empty")
	}
	witness!(c, items)
	if judge(expected, items, 1) != Allocated {
		crash "a heap allocation went undetected"
	}
	Star.mark!("mutant:allocates")
	Fuzz.keep
}

## A literal case through the arbitrary-bits pieces: offset 4 takes the
## upper bound verbatim, and step mode 1 the step's magnitude.
sample : I128, I128, I128, U8, U16 -> Input
sample = |lower, upper, step, shape, count| {
	piece = |raw| { kind: 1, hi: raw.shr_wrap(64).to_u64_wrap(), lo: raw.to_u64_wrap() }
	step_mode = if (step == 0) 3 else if (step < 0) 4 else 1
	Input.{ lower: piece(lower), upper: piece(upper), step: piece(step), step_mode, count, offset: 4, shape }
}

target = Star.suite([
	Fuzz.target_with!({
		examples: [
			Fuzz.example({ name: "exclusive-on-member", revision: "1", make: || sample(0, whole(3), whole(1), 0, 0) }),
			Fuzz.example({ name: "inclusive-on-member", revision: "1", make: || sample(0, whole(3), whole(1), 1, 0) }),
			Fuzz.example({ name: "from-anchored-at-lower", revision: "1", make: || sample(500_000_000_000_000_000, 3_500_000_000_000_000_000, 700_000_000_000_000_000, 2, 0) }),
			Fuzz.example({ name: "exclusive-by-tenths", revision: "1", make: || sample(0, whole(1), 300_000_000_000_000_000, 0, 0) }),
			Fuzz.example({ name: "exclusive-from-on-member", revision: "1", make: || sample(0, whole(3), whole(1), 2, 0) }),
			Fuzz.example({ name: "inclusive-from", revision: "1", make: || sample(500_000_000_000_000_000, 3_300_000_000_000_000_000, 700_000_000_000_000_000, 3, 0) }),
			Fuzz.example({ name: "until-on-member", revision: "1", make: || sample(whole(1), whole(4), whole(1), 5, 0) }),
			Fuzz.example({ name: "zero-step", revision: "1", make: || sample(whole(1), whole(3), 0, 1, 0) }),
			Fuzz.example({ name: "stops-before-overflow", revision: "1", make: || sample(Dec.to_attos(Dec.highest - 1.5), I128.highest, whole(1), 1, 0) }),
			Fuzz.example({ name: "until-at-top", revision: "1", make: || sample(Dec.to_attos(Dec.highest - 0.5), I128.highest, whole(1), 5, 0) }),
			Fuzz.example({ name: "to-negative", revision: "1", make: || sample(whole(-2), whole(1), whole(1), 4, 0) }),
			Fuzz.example({ name: "direct-from", revision: "1", make: || sample(whole(-2), whole(2), whole(1), 7, 1) }),
			Fuzz.example({ name: "empty-inverted", revision: "1", make: || sample(whole(3), whole(1), whole(1), 1, 0) }),
		],
		name: "fdDecRange",
		generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
		test!,
		show: |input| Str.inspect(case_of(input)),
	}).with_goals([
		"iterate",
		"empty",
		"exclusive on a member",
		"inclusive on a member",
		"zero step",
		"from anchored at lower",
		"mutant:from-anchored-at-upper",
		"mutant:from-ascending",
		"stops before overflow",
		"until at the top",
		"direct from",
		"mutant:exclusive-includes-upper",
		"mutant:skips-lower",
		"mutant:inclusive-drops-upper",
		"mutant:wraps-past-highest",
		"mutant:zero-step-yields-lower",
		"mutant:until-includes-end",
		"mutant:direct-from-empty",
		"mutant:allocates",
	]),
	# Iterating n members is linear in n.
	Bench.workload({
		name: "inclusive range by one atto",
		cases: [1024, 2048, 4096, 8192, 16384, 32768],
		setup: |n| Dec.range_inclusive_to(0, Dec.from_attos(n.to_i128())).step_by(Dec.from_attos(1)),
		run: |range| range.iter().fold(0, |count, _| count + 1),
		max_growth: Linear,
	}),
])
