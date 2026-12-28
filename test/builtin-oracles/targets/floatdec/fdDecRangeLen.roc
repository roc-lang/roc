app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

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

## Ranges up to this length are also materialized with `List.from_iter`.
limit : U64
limit = 512

dec : I128 -> Dec
dec = |attos| Dec.from_attos(attos)

Lengths : { direct : Try(U64, [Unknown]), range : Try(U64, [Unknown]), iter : Try(U64, [Unknown]) }

## The three places a length is reported: `Dec.range_len_if_known`, the
## constructed `Range`, and the `Iter` that iterates it. `Dec.to` and
## `Dec.until` have no `Range`; their iterator's length stands in.
lengths : DecRangeModel.Case -> Lengths
lengths = |c| {
	l = dec(c.lower)
	u = dec(c.upper)
	s = dec(c.step)
	bound = DecRangeModel.bound_of(c.shape)
	direct = Dec.range_len_if_known(l, u, s, bound)
	stepped = |range| if (c.stepped) range.step_by(s) else range
	range = match c.shape {
		ExclusiveTo => Ok(stepped(Dec.range_exclusive_to(l, u)))
		InclusiveTo => Ok(stepped(Dec.range_inclusive_to(l, u)))
		ExclusiveFrom => Ok(stepped(Dec.range_exclusive_from(u, l)))
		InclusiveFrom => Ok(stepped(Dec.range_inclusive_from(u, l)))
		_ => Err(NoRange)
	}
	match (c.shape, range) {
		(To, _) => {
			from_iter = Dec.to(l, u).len_if_known()
			{ direct: from_iter, range: from_iter, iter: from_iter }
		}
		(Until, _) => {
			from_iter = Dec.until(l, u).len_if_known()
			{ direct: from_iter, range: from_iter, iter: from_iter }
		}
		(Direct(_, direction), _) => {
			from_iter = Dec.range_iter(l, u, s, bound, direction, direct).len_if_known()
			{ direct, range: direct, iter: from_iter }
		}
		(_, Ok(r)) => { direct, range: r.len_if_known(), iter: r.iter().len_if_known() }
		(_, Err(NoRange)) => { direct, range: direct, iter: direct }
	}
}

## `Dec.to` and `Dec.until` never claim a length; ranges report the exact
## length whenever it fits in a U64 ("Return the exact range length when it
## fits in a [U64]"; "An `Ok` length must be the exact number of values the
## range will yield").
Verdict : [Correct, WrongDirect, WrongRange, WrongIter, WrongCollected]

judge : DecRangeModel.Case, Lengths, List(I128), List(I128) -> Verdict
judge = |c, observed, expected_items, collected| {
	expected = match c.shape {
		To | Until => Err(Unknown)
		_ => DecRangeModel.len(c)
	}
	if observed.direct != expected {
		WrongDirect
	} else if observed.range != expected {
		WrongRange
	} else if observed.iter != expected {
		WrongIter
	} else if collected != expected_items {
		WrongCollected
	} else {
		Correct
	}
}

mutant! : Str, DecRangeModel.Case, Lengths, List(I128), List(I128), Verdict => {}
mutant! = |goal, c, faulty, expected_items, collected, verdict| {
	if judge(c, faulty, expected_items, collected) != verdict {
		crash "${goal} went undetected"
	}
	Star.mark!(goal)
}

whole : I128 -> I128
whole = |n| n * DecModel.scale_i

witness! : DecRangeModel.Case, Lengths, List(I128) => {}
witness! = |c, observed, items| {
	if c.lower == 0 and c.upper == whole(3) and c.step == whole(1) and c.shape == ExclusiveTo {
		Star.mark!("exclusive on a member")
		mutant!("mutant:exclusive-counts-upper", c, { ..observed, direct: Ok(4) }, items, items, WrongDirect)
		mutant!("mutant:range-length-unknown", c, { ..observed, range: Err(Unknown) }, items, items, WrongRange)
		mutant!("mutant:iter-drops-length", c, { ..observed, iter: Err(Unknown) }, items, items, WrongIter)
		mutant!("mutant:from-iter-drops-last", c, observed, items, items.drop_last(1), WrongCollected)
	}
	if c.step == 0 and c.shape == InclusiveTo {
		Star.mark!("zero step")
		mutant!("mutant:zero-step-counts-lower", c, { ..observed, direct: Ok(1), range: Ok(1), iter: Ok(1) }, items, items, WrongDirect)
	}
	if c.shape == To {
		Star.mark!("to claims nothing")
		mutant!("mutant:to-claims-length", c, { ..observed, iter: Ok(4) }, items, items, WrongIter)
	}
	# Exactly 2^64 members do not fit in a U64.
	if c.lower == 0 and c.upper == 18_446_744_073_709_551_615 and c.step == 1 and c.shape == InclusiveTo {
		Star.mark!("length beyond U64")
		mutant!("mutant:length-wraps", c, { ..observed, direct: Ok(0) }, items, items, WrongDirect)
	}
}

## Every reported length must be exact when it fits, and `List.from_iter`,
## which may trust the reported length, must produce exactly the members.
test! : Input => Fuzz.Outcome
test! = |input| {
	c = case_of(input)
	{ value: observed, stats } = Star.measure!("range_len", || lengths(c))
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.reallocs != 0 or stats.requested_bytes != 0) {
		crash "unexpected allocation in Dec range length"
	}
	expected_items = DecRangeModel.prefix(c, limit)
	# Judge the claims before iterating: iterating past an `Ok` claim
	# crashes inside `Iter.custom`.
	claimed = judge(c, observed, expected_items, expected_items)
	if claimed != Correct {
		crash "Dec range length ${Str.inspect(claimed)} for ${Str.inspect(c)}: expected ${Str.inspect(DecRangeModel.len(c))}, got ${Str.inspect(observed)}"
	}
	collected =
		if DecRangeModel.count(c) <= limit.to_u128() {
			l = dec(c.lower)
			u = dec(c.upper)
			s = dec(c.step)
			members = match c.shape {
				To => Dec.to(l, u)
				Until => Dec.until(l, u)
				Direct(bound, direction) => Dec.range_iter(l, u, s, bound, direction, Dec.range_len_if_known(l, u, s, bound))
				ExclusiveTo => (if (c.stepped) Dec.range_exclusive_to(l, u).step_by(s) else Dec.range_exclusive_to(l, u)).iter()
				InclusiveTo => (if (c.stepped) Dec.range_inclusive_to(l, u).step_by(s) else Dec.range_inclusive_to(l, u)).iter()
				ExclusiveFrom => (if (c.stepped) Dec.range_exclusive_from(u, l).step_by(s) else Dec.range_exclusive_from(u, l)).iter()
				InclusiveFrom => (if (c.stepped) Dec.range_inclusive_from(u, l).step_by(s) else Dec.range_inclusive_from(u, l)).iter()
			}
			List.from_iter(members).map(Dec.to_attos)
		} else {
			expected_items
		}
	verdict = judge(c, observed, expected_items, collected)
	if verdict != Correct {
		crash "Dec range length ${Str.inspect(verdict)} for ${Str.inspect(c)}: expected ${Str.inspect(DecRangeModel.len(c))}, got ${Str.inspect(observed)}, collected ${Str.inspect(collected.map(dec))}"
	}
	witness!(c, observed, expected_items)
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

target = Fuzz.target_with!({
	examples: [
		Fuzz.example({ name: "exclusive-on-member", revision: "1", make: || sample(0, whole(3), whole(1), 0, 0) }),
		Fuzz.example({ name: "zero-step", revision: "1", make: || sample(whole(1), whole(3), 0, 1, 0) }),
		Fuzz.example({ name: "to", revision: "1", make: || sample(whole(1), whole(4), whole(1), 4, 0) }),
		Fuzz.example({ name: "length-beyond-u64", revision: "1", make: || sample(0, 18_446_744_073_709_551_615, 1, 1, 0) }),
		# 0, 2 < 2.000000000000000001: two members. The quotient
		# 1.0000000000000000005 has its fraction beyond 18 places.
		Fuzz.example({ name: "exclusive-fraction-beyond-18-places", revision: "1", make: || sample(0, 2_000_000_000_000_000_001, whole(2), 0, 0) }),
		# 10^21 + 1 members: no U64 length, and 1000 / 1 atto overflows a Dec.
		Fuzz.example({ name: "tiny-step-wide-range", revision: "1", make: || sample(0, whole(1000), 1, 1, 0) }),
		# 35 members, although upper - lower overflows a Dec.
		Fuzz.example({ name: "distance-beyond-dec", revision: "1", make: || sample(I128.lowest, I128.highest, 10_000_000_000_000_000_000_000_000_000_000_000_000, 1, 0) }),
	],
	name: "fdDecRangeLen",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: |input| Str.inspect(case_of(input)),
}).with_goals([
	"exclusive on a member",
	"zero step",
	"to claims nothing",
	"length beyond U64",
	"mutant:exclusive-counts-upper",
	"mutant:range-length-unknown",
	"mutant:iter-drops-length",
	"mutant:from-iter-drops-last",
	"mutant:zero-step-counts-lower",
	"mutant:to-claims-length",
	"mutant:length-wraps",
])
