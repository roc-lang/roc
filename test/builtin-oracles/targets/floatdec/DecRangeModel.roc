import DecModel
import Limb

## The members of a `Dec` range from exact attos arithmetic: lower + k * step
## for every k >= 0 that satisfies the upper bound, and none for a
## non-positive step. `From` ranges have the same members, iterated down
## from the last one.
DecRangeModel :: {}.{
	Bound : [Exclusive, Inclusive]

	Direction : [To, From]

	Shape : [ExclusiveTo, InclusiveTo, ExclusiveFrom, InclusiveFrom, To, Until, Direct(Bound, Direction)]

	Case : { lower : I128, upper : I128, step : I128, shape : Shape, stepped : Bool }

	## A lower bound, a step and a member count, from which the upper bound
	## is placed on a member, an atto either side of one, halfway between
	## two, next to the top of the range, or at an independent value.
	Spec : { lower : DecModel.Piece, upper : DecModel.Piece, step : DecModel.Piece, step_mode : U8, count : U16, offset : U8, shape : U8 }

	## The default constructors step by one; `step_by` replaces the step.
	## `Dec.to` and `Dec.until` always step by one.
	case_of : Spec -> Case
	case_of = |input| {
		lower = DecModel.attos(input.lower)
		magnitude = Limb.magnitude(DecModel.attos(input.step)).to_i128_wrap()
		shape = match input.shape {
			0 => ExclusiveTo
			1 => InclusiveTo
			2 => ExclusiveFrom
			3 => InclusiveFrom
			4 => To
			5 => Until
			6 => Direct(Exclusive, if (input.count % 2 == 0) To else From)
			_ => Direct(Inclusive, if (input.count % 2 == 0) To else From)
		}
		fixed = shape == To or shape == Until or input.step_mode == 0
		step =
			if fixed {
				DecModel.scale_i
			} else {
				match input.step_mode {
					1 => if (magnitude <= 0) 1 else magnitude
					2 => (magnitude % 1000) + 1
					3 => 0
					_ => if (magnitude <= 0) -1 else 0 - magnitude
				}
			}
		n = (input.count % 300).to_i128()
		on_member = lower.plus_wrap(step.times_wrap(n))
		upper = match input.offset {
			0 => on_member
			1 => on_member.plus_wrap(1)
			2 => on_member.minus_wrap(1)
			3 => on_member.plus_wrap(I128.div_trunc_by(step, 2))
			4 => DecModel.attos(input.upper)
			_ => I128.highest.minus_wrap(I128.div_trunc_by(step, 3))
		}
		{ lower, upper, step, shape, stepped: !fixed }
	}

	bound_of : Shape -> Bound
	bound_of = |shape|
		match shape {
			ExclusiveTo | ExclusiveFrom | Until => Exclusive
			InclusiveTo | InclusiveFrom | To => Inclusive
			Direct(bound, _) => bound
		}

	direction_of : Shape -> Direction
	direction_of = |shape|
		match shape {
			ExclusiveFrom | InclusiveFrom => From
			Direct(_, direction) => direction
			_ => To
		}

	## The zero-based index of the last member, or `Err(Empty)`.
	## Only the full range at one-atto steps has 2^128 members (last index U128.highest),
	## which never overflows a U128 index.
	last_index : Case -> Try(U128, [Empty])
	last_index = |case| {
		lower = case.lower
		upper = case.upper
		step = case.step
		bound = bound_of(case.shape)
		if step <= 0 or upper < lower or (upper == lower and bound == Exclusive) {
			Err(Empty)
		} else {
			# Between two I128 values, the wrapped U128 difference is exact.
			distance = upper.to_u128_wrap().minus_wrap(lower.to_u128_wrap())
			parts = Limb.div(Limb.from(distance), step.to_u128_wrap())
			whole = parts.quotient.lo
			Ok(if (bound == Exclusive and parts.remainder == 0) whole - 1 else whole)
		}
	}

	## The number of members, saturating at U128.highest (only the full
	## range at one-atto steps has 2^128 members).
	count : Case -> U128
	count = |case|
		match last_index(case) {
			Err(Empty) => 0
			Ok(last) => last.plus_saturated(1)
		}

	## The k-th member (k < count), in attos.
	member : Case, U128 -> I128
	member = |case, k| case.lower.plus_wrap(case.step.times_wrap(k.to_i128_wrap()))

	## The first `limit` members in iteration order.
	prefix : Case, U64 -> List(I128)
	prefix = |case, limit|
		match last_index(case) {
			Err(Empty) => []
			Ok(last) => {
				take = if (last < limit.to_u128()) last.to_u64_wrap() + 1 else limit
				down = direction_of(case.shape) == From
				var $members = List.with_capacity(take)
				var $i = 0.U128
				while $i < take.to_u128() {
					k = if (down) last - $i else $i
					$members = $members.append(member(case, k))
					$i = $i + 1
				}
				$members
			}
		}

	## The exact length when it fits in a U64.
	len : Case -> Try(U64, [Unknown])
	len = |case|
		match last_index(case) {
			Err(Empty) => Ok(0)
			Ok(last) => if (last < U64.highest.to_u128()) Ok(last.to_u64_wrap() + 1) else Err(Unknown)
		}
}
