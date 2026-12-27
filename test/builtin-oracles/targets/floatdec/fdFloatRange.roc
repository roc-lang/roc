app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import FloatOrder
import OraclePolicy

## A width, raw bits for the lower bound and the step, and a member count
## from which the upper bound is placed (on the count-th sum, a few units in
## the last place either side, or at independent bits), plus the
## constructor.
Input := { double : Bool, lower : FloatOrder.Piece, step : FloatOrder.Piece, upper : FloatOrder.Piece, count : U8, offset : U8, shape : U8 }.{
	parser_for : _
	encoder_for : _

	generator_for : Fuzz.FuzzEncoding -> Fuzz.Generator(Input)
	generator_for = |_| {
		{
			double: Fuzz.map(Fuzz.u8_in(0, 1), |bit| bit == 1),
			lower: FloatOrder.piece,
			step: FloatOrder.piece,
			upper: FloatOrder.piece,
			count: Fuzz.u8,
			offset: Fuzz.u8_in(0, 4),
			shape: Fuzz.u8_in(0, 4),
		}.Fuzz
	}
}

## Ranges are compared on at most this many members.
limit : U64
limit = 600

Shape : [ExclusiveTo, InclusiveTo, DirectTo([Exclusive, Inclusive]), DirectFrom]

shape_of : U8 -> Shape
shape_of = |n|
	match n {
		0 => ExclusiveTo
		1 => InclusiveTo
		2 => DirectTo(Exclusive)
		3 => DirectTo(Inclusive)
		_ => DirectFrom
	}

bound_of : Shape -> [Exclusive, Inclusive]
bound_of = |shape|
	match shape {
		ExclusiveTo | DirectTo(Exclusive) | DirectFrom => Exclusive
		_ => Inclusive
	}

## Float ranges iterate by repeated IEEE addition from `lower` (Builtin.roc:
## "IEEE floats deliberately support only `_to` constructors" with
## "repeated-addition/stall semantics"): emit the current value while it
## satisfies the upper bound, then stop at the first sum that does not
## exceed it. A step that is not positive (including NaN) yields nothing.
## A manually built `From` range is empty ("floats do not claim exact
## reversibility"); `test!` handles that shape.
members : num, num, num, num, [Exclusive, Inclusive], U64 -> List(num)
	where [num.is_lt : num, num -> Bool, num.is_lte : num, num -> Bool, num.is_gt : num, num -> Bool, num.plus : num, num -> num]
members = |zero, lower, upper, step, bound, cap| {
	if !(step > zero) {
		[]
	} else {
		var $out = []
		var $item = lower
		var $going = Bool.True
		while $going and $out.len() < cap {
			within = match bound {
				Exclusive => $item < upper
				Inclusive => $item <= upper
			}
			if within {
				$out = $out.append($item)
				next = $item + step
				if next > $item {
					$item = next
				} else {
					$going = Bool.False
				}
			} else {
				$going = Bool.False
			}
		}
		$out
	}
}

Observed : { items : List(U64), walked : U64, len : Try(U64, [Unknown]), iter_len : Try(U64, [Unknown]) }

Verdict : [Correct, WrongMembers, WrongCount, WrongLength, LengthNotExact, Allocated]

## A length claim is either `Unknown` or the exact member count ("An `Ok`
## length must be the exact number of values the range will yield"); a
## count that reached the comparison limit is never claimed.
exact : List(U64), Try(U64, [Unknown]) -> Bool
exact = |expected, claim|
	match claim {
		Ok(n) => expected.len() < limit and n == expected.len()
		Err(Unknown) => Bool.True
	}

## Members are compared by their bits (NaN never appears: a NaN bound
## or step yields nothing). The iterator carries the range's own claim.
judge : List(U64), Observed, U64 -> Verdict
judge = |expected, o, allocations|
	if allocations != 0 {
		Allocated
	} else if o.items.len() != expected.len() or o.walked != expected.len() {
		WrongCount
	} else if o.items != expected {
		WrongMembers
	} else if !exact(expected, o.len) {
		WrongLength
	} else if o.iter_len != o.len {
		LengthNotExact
	} else {
		Correct
	}

## Claims are judged before iterating: iterating past an `Ok` claim crashes
## inside `Iter.custom` instead of reaching the judge.
claims! : List(U64), Try(U64, [Unknown]), Try(U64, [Unknown]), Str => {}
claims! = |expected, len, iter_len, context|
	if !exact(expected, len) {
		crash "float range WrongLength for ${context}: expected ${Str.inspect(expected)}, claimed ${Str.inspect(len)}"
	} else if iter_len != len {
		crash "float range LengthNotExact for ${context}: the range claims ${Str.inspect(len)}, its iterator ${Str.inspect(iter_len)}"
	} else {
		{}
	}

## The iterator under test, for each width and shape.
range64 : F64, F64, F64, Shape -> Iter(F64)
range64 = |lower, upper, step, shape|
	match shape {
		ExclusiveTo => F64.range_exclusive_to(lower, upper).step_by(step).iter()
		InclusiveTo => F64.range_inclusive_to(lower, upper).step_by(step).iter()
		DirectTo(bound) => F64.range_iter(lower, upper, step, bound, To, F64.range_len_if_known(lower, upper, step, bound))
		DirectFrom => F64.range_iter(lower, upper, step, Exclusive, From, F64.range_len_if_known(lower, upper, step, Exclusive))
	}

range32 : F32, F32, F32, Shape -> Iter(F32)
range32 = |lower, upper, step, shape|
	match shape {
		ExclusiveTo => F32.range_exclusive_to(lower, upper).step_by(step).iter()
		InclusiveTo => F32.range_inclusive_to(lower, upper).step_by(step).iter()
		DirectTo(bound) => F32.range_iter(lower, upper, step, bound, To, F32.range_len_if_known(lower, upper, step, bound))
		DirectFrom => F32.range_iter(lower, upper, step, Exclusive, From, F32.range_len_if_known(lower, upper, step, Exclusive))
	}

## The default constructors' own step of one, without `step_by`.
plain64 : F64, F64, Shape -> Iter(F64)
plain64 = |lower, upper, shape|
	match shape {
		InclusiveTo => F64.range_inclusive_to(lower, upper).iter()
		_ => F64.range_exclusive_to(lower, upper).iter()
	}

plain32 : F32, F32, Shape -> Iter(F32)
plain32 = |lower, upper, shape|
	match shape {
		InclusiveTo => F32.range_inclusive_to(lower, upper).iter()
		_ => F32.range_exclusive_to(lower, upper).iter()
	}

count_walk : Iter(a) -> U64
count_walk = |it| it.fold(0, |n, _| n + 1)

## Place the upper bound relative to the count-th repeated sum.
upper_of : FloatOrder.Format, U64, U64, U64, Input, (U64, U64 -> U64) -> U64
upper_of = |fmt, lower, step, upper_raw, input, sum_bits| {
	on = (0.U64).until(input.count.to_u64()).iter().fold(lower, |acc, _| sum_bits(acc, step))
	max_bits = if (fmt == FloatOrder.double) U64.highest else 0xFFFF_FFFF
	match input.offset {
		0 => on
		1 => if (on < max_bits) on + 1 else on
		2 => if (on > 0) on - 1 else on
		3 => upper_raw
		_ => FloatOrder.boundary(fmt, 2)
	}
}

mutant! : Str, List(U64), Observed, Verdict => {}
mutant! = |goal, expected, faulty, verdict| {
	if judge(expected, faulty, 0) != verdict {
		crash "${goal} went undetected"
	}
	Star.mark!(goal)
}

witness! : Input, List(U64), Observed => {}
witness! = |input, expected, o| {
	one = if (input.double) 0x3ff0000000000000 else 0x3f800000
	if input.count == 3 and input.offset == 0 and expected.len() == 3 {
		Star.mark!("exclusive on a sum")
		mutant!("mutant:exclusive-includes-upper", expected, { ..o, items: o.items.append(o.items.last() ?? 0), walked: o.walked + 1 }, WrongCount)
	}
	if input.count == 3 and input.offset == 0 and expected.len() == 4 {
		Star.mark!("inclusive on a sum")
		mutant!("mutant:inclusive-drops-upper", expected, { ..o, items: o.items.drop_last(1), walked: o.walked - 1 }, WrongCount)
		mutant!("mutant:claims-one-too-many", expected, { ..o, len: Ok(5), iter_len: Ok(5) }, WrongLength)
	}
	if expected.len() == 1 and o.items == [FloatOrder.boundary(if (input.double) FloatOrder.double else FloatOrder.single, 15)] {
		Star.mark!("stalled sum")
		mutant!("mutant:repeats-stalled-value", expected, { ..o, items: o.items.append(o.items.first() ?? 0), walked: 2 }, WrongCount)
	}
	if shape_of(input.shape) == DirectFrom and expected.is_empty() {
		Star.mark!("float from is empty")
		mutant!("mutant:from-iterates", expected, { ..o, items: [one], walked: 1 }, WrongCount)
	}
	if expected.is_empty() and o.len == Ok(0) {
		Star.mark!("known empty")
		mutant!("mutant:empty-claims-one", expected, { ..o, len: Ok(1), iter_len: Ok(1) }, WrongLength)
		mutant!("mutant:iter-drops-claim", expected, { ..o, iter_len: Err(Unknown) }, LengthNotExact)
	}
	if expected.len() == 3 and o.len == Err(Unknown) {
		Star.mark!("unknown length")
		mutant!("mutant:claims-zero", expected, { ..o, len: Ok(0), iter_len: Ok(0) }, WrongLength)
	}
	if expected.len() == 3 and o.items.get(1) != Ok(one) {
		Star.mark!("fractional members")
		mutant!("mutant:multiplies-instead-of-adds", expected, { ..o, items: o.items.set(2, (o.items.get(2) ?? 0).plus_wrap(1)) ?? o.items }, WrongMembers)
	}
}

## The members must be exactly the repeated sums, the walk must agree with
## them, the lengths must be exact claims, and nothing allocates.
test! : Input => Fuzz.Outcome
test! = |input| {
	if input.offset > 4 or input.shape > 4 or input.lower.kind > 3 or input.step.kind > 3 or input.upper.kind > 3 {
		return Fuzz.reject
	}
	fmt = if (input.double) FloatOrder.double else FloatOrder.single
	shape = shape_of(input.shape)
	bound = bound_of(shape)
	lower_bits = FloatOrder.bits_of(fmt, input.lower)
	step_bits = FloatOrder.bits_of(fmt, input.step)
	{ expected, observed, allocations } =
		if input.double {
			sum = |a, b| F64.to_bits(F64.from_bits(a) + F64.from_bits(b))
			upper_bits = upper_of(fmt, lower_bits, step_bits, FloatOrder.bits_of(fmt, input.upper), input, sum)
			lower = F64.from_bits(lower_bits)
			upper = F64.from_bits(upper_bits)
			step = F64.from_bits(step_bits)
			model = if (shape == DirectFrom) [] else members(0.0, lower, upper, step, bound, limit).map(F64.to_bits)
			range_len = match shape {
				ExclusiveTo => F64.range_exclusive_to(lower, upper).step_by(step).len_if_known()
				InclusiveTo => F64.range_inclusive_to(lower, upper).step_by(step).len_if_known()
				_ => F64.range_len_if_known(lower, upper, step, bound)
			}
			iter_len = range64(lower, upper, step, shape).len_if_known()
			claims!(model, range_len, iter_len, Str.inspect({ double: input.double, lower: lower_bits, step: step_bits, shape }))
			{ value: walked, stats } = Star.measure!("iterate", || count_walk(range64(lower, upper, step, shape).take_first(limit)))
			items = range64(lower, upper, step, shape).take_first(limit).fold([], |acc, x| acc.append(F64.to_bits(x)))
			# One as the step exercises the plain constructors too.
			if step == 1 and shape != DirectFrom and !(shape == DirectTo(Exclusive)) and !(shape == DirectTo(Inclusive)) {
				plain = plain64(lower, upper, shape).take_first(limit).fold([], |acc, x| acc.append(F64.to_bits(x)))
				if plain != items {
					crash "the default step of one differs from step_by(1)"
				}
				Star.mark!("default step")
			}
			{
				expected: model,
				observed: { items, walked, len: range_len, iter_len },
				allocations: OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes),
			}
		} else {
			sum = |a, b| F32.to_bits(F32.from_bits(a.to_u32_wrap()) + F32.from_bits(b.to_u32_wrap())).to_u64()
			upper_bits = upper_of(fmt, lower_bits, step_bits, FloatOrder.bits_of(fmt, input.upper), input, sum)
			lower = F32.from_bits(lower_bits.to_u32_wrap())
			upper = F32.from_bits(upper_bits.to_u32_wrap())
			step = F32.from_bits(step_bits.to_u32_wrap())
			model = if (shape == DirectFrom) [] else members(0.0, lower, upper, step, bound, limit).map(|x| F32.to_bits(x).to_u64())
			range_len = match shape {
				ExclusiveTo => F32.range_exclusive_to(lower, upper).step_by(step).len_if_known()
				InclusiveTo => F32.range_inclusive_to(lower, upper).step_by(step).len_if_known()
				_ => F32.range_len_if_known(lower, upper, step, bound)
			}
			iter_len = range32(lower, upper, step, shape).len_if_known()
			claims!(model, range_len, iter_len, Str.inspect({ double: input.double, lower: lower_bits, step: step_bits, shape }))
			{ value: walked, stats } = Star.measure!("iterate", || count_walk(range32(lower, upper, step, shape).take_first(limit)))
			items = range32(lower, upper, step, shape).take_first(limit).fold([], |acc, x| acc.append(F32.to_bits(x).to_u64()))
			if step == 1 and shape != DirectFrom and !(shape == DirectTo(Exclusive)) and !(shape == DirectTo(Inclusive)) {
				plain = plain32(lower, upper, shape).take_first(limit).fold([], |acc, x| acc.append(F32.to_bits(x).to_u64()))
				if plain != items {
					crash "F32 default step of one differs from step_by(1)"
				}
				Star.mark!("default step")
			}
			{
				expected: model,
				observed: { items, walked, len: range_len, iter_len },
				allocations: OraclePolicy.measured_allocations(stats.allocs + stats.reallocs + stats.requested_bytes),
			}
		}
	verdict = judge(expected, observed, allocations)
	if verdict != Correct {
		crash "float range ${Str.inspect(verdict)} for ${Str.inspect({ double: input.double, lower: lower_bits, step: step_bits, shape })}: expected ${Str.inspect(expected)}, got ${Str.inspect(observed)}"
	}
	witness!(input, expected, observed)
	if judge(expected, observed, 1) != Allocated {
		crash "a heap allocation went undetected"
	}
	Star.mark!("mutant:allocates")
	Fuzz.keep
}

sample : Bool, U64, U64, U8, U8, U8 -> Input
sample = |double, lower, step, count, offset, shape|
	Input.{ double, lower: { kind: 1, raw: lower }, step: { kind: 1, raw: step }, upper: { kind: 1, raw: 0 }, count, offset, shape }

property = Fuzz.target_with!({
	examples: [
		# 0.1 three times: 0, 0.1, 0.2 below the third sum 0.30000000000000004.
		Fuzz.example({ name: "exclusive-on-sum", revision: "1", make: || sample(Bool.True, 0, 0x3fb999999999999a, 3, 0, 0) }),
		Fuzz.example({ name: "inclusive-on-sum", revision: "1", make: || sample(Bool.True, 0, 0x3fb999999999999a, 3, 0, 1) }),
		Fuzz.example({ name: "single-inclusive-on-sum", revision: "1", make: || sample(Bool.False, 0, 0x3dcccccd, 3, 0, 3) }),
		# 2^53 + 1 rounds back to 2^53: one member, then the sum stalls.
		Fuzz.example({ name: "stalled-sum", revision: "1", make: || sample(Bool.True, 0x4340000000000000, 0x3ff0000000000000, 5, 0, 1) }),
		Fuzz.example({ name: "single-stalled-sum", revision: "1", make: || sample(Bool.False, 0x4b800000, 0x3f800000, 5, 0, 1) }),
		Fuzz.example({ name: "float-from", revision: "1", make: || sample(Bool.True, 0, 0x3ff0000000000000, 3, 0, 4) }),
		Fuzz.example({ name: "zero-step", revision: "1", make: || sample(Bool.True, 0, 0, 3, 3, 1) }),
		Fuzz.example({ name: "nan-step", revision: "1", make: || sample(Bool.True, 0, 0x7ff8000000000000, 3, 3, 1) }),
		Fuzz.example({ name: "default-step", revision: "1", make: || sample(Bool.True, 0xc000000000000000, 0x3ff0000000000000, 4, 1, 0) }),
		Fuzz.example({ name: "direct-exclusive-on-sum", revision: "1", make: || sample(Bool.True, 0, 0x3fb999999999999a, 3, 0, 2) }),
		Fuzz.example({ name: "direct-known-empty", revision: "1", make: || sample(Bool.True, 0x3ff0000000000000, 0x3ff0000000000000, 0, 0, 2) }),
		Fuzz.example({ name: "single-exclusive-on-sum", revision: "1", make: || sample(Bool.False, 0, 0x3dcccccd, 3, 0, 0) }),
		Fuzz.example({ name: "single-inclusive-to", revision: "1", make: || sample(Bool.False, 0, 0x3dcccccd, 3, 0, 1) }),
		Fuzz.example({ name: "single-direct-exclusive", revision: "1", make: || sample(Bool.False, 0, 0x3dcccccd, 3, 0, 2) }),
		Fuzz.example({ name: "single-float-from", revision: "1", make: || sample(Bool.False, 0, 0x3f800000, 3, 0, 4) }),
		Fuzz.example({ name: "single-direct-known-empty", revision: "1", make: || sample(Bool.False, 0x3f800000, 0x3f800000, 0, 0, 2) }),
		Fuzz.example({ name: "infinite-upper", revision: "1", make: || sample(Bool.True, 0x7fe0000000000000, 0x7fe0000000000000, 0, 4, 1) }),
	],
	name: "fdFloatRange",
	generator: Input.generator_for(Fuzz.FuzzEncoding.Default),
	test!,
	show: Str.inspect,
}).with_goals([
	"iterate",
	"default step",
	"exclusive on a sum",
	"inclusive on a sum",
	"stalled sum",
	"float from is empty",
	"known empty",
	"fractional members",
	"mutant:exclusive-includes-upper",
	"mutant:inclusive-drops-upper",
	"unknown length",
	"mutant:claims-one-too-many",
	"mutant:iter-drops-claim",
	"mutant:repeats-stalled-value",
	"mutant:from-iterates",
	"mutant:empty-claims-one",
	"mutant:claims-zero",
	"mutant:multiplies-instead-of-adds",
	"mutant:allocates",
])

target = Star.suite([
	property,
	Bench.workload({
		name: "F64 stepped range",
		cases: [1024.U64, 2048, 4096, 8192, 16384, 32768],
		setup: |n| F64.range_inclusive_to(0.0, n.to_f64()).step_by(1.0),
		run: |r| r.iter().fold(0.U64, |c, _| c + 1),
		max_growth: Linear,
	}),
	Bench.workload({
		name: "F32 stepped range",
		cases: [1024.U64, 2048, 4096, 8192, 16384, 32768],
		setup: |n| F32.range_inclusive_to(0.0, n.to_f32()).step_by(1.0),
		run: |r| r.iter().fold(0.U64, |c, _| c + 1),
		max_growth: Linear,
	}),
])
