import pf.Star
import SoftFloat

## The width-independent half of the F32 and F64 arithmetic targets:
## relational input picks, the soft-float expectation, the judge, and the
## named boundary cases with their injected faults. Values are raw bits
## widened to U64; every comparison is bit-exact except that any NaN
## matches any NaN.
FloatArith :: {}.{
	Format : SoftFloat.Format

	Obs : {
		plus : U64,
		minus : U64,
		times : U64,
		div_by : U64,
		abs_diff : U64,
		div_trunc : U64,
		div_floor : U64,
		rem : U64,
		negate : U64,
		abs : U64,
		sqrt : Try(U64, [Skipped]),
		sqrt_try : Try(U64, [SqrtOfNegative]),
	}

	Failure : [
		Correct,
		WrongPlus,
		WrongMinus,
		WrongTimes,
		WrongDiv,
		WrongAbsDiff,
		WrongDivTrunc,
		WrongDivFloor,
		WrongRem,
		WrongNegate,
		WrongAbs,
		WrongSqrt,
		WrongSqrtTry,
		Allocated,
	]

	Field : [Plus, Minus, Times, Div, AbsDiff, DivTrunc, DivFloor, Rem, Negate, Abs, Sqrt, SqrtTryOk, SqrtTryErr]

	Fault : { goal : Str, field : Field, value : U64 }

	Case : { name : Str, a : U64, b : U64, faults : List(Fault) }

	## Derive the second operand from the first most of the time: equal,
	## negated, a few ULP away, half an ULP of the first (a rounding tie),
	## the same binade (cancellation), a subnormal, a product at the overflow
	## threshold, or the first scaled by a power of two.
	pick_b : Format, U64, U64, U8, U8 -> U64
	pick_b = |f, a, b, relation, k| {
		# ULP steps can carry or borrow out of a 32-bit pattern.
		width = SoftFloat.sign_bit(f).shl_wrap(1).minus_wrap(1)
		pick(f, a, b, relation, k).bitwise_and(width)
	}

	pick : Format, U64, U64, U8, U8 -> U64
	pick = |f, a, b, relation, k| {
		max = SoftFloat.max_biased(f)
		mask = SoftFloat.mant_mask(f)
		a_neg = a.bitwise_and(SoftFloat.sign_bit(f)) != 0
		b_neg = b.bitwise_and(SoftFloat.sign_bit(f)) != 0
		a_exp = a.shr_zf_wrap(f.mant).bitwise_and(max)
		p = f.mant.to_u64() + 1
		steps = (k % 8).to_u64()
		match relation {
			1 => a
			2 => SoftFloat.negate(f, a)
			3 => a.plus_wrap(steps)
			4 => a.minus_wrap(steps)
			5 => if (a_exp > p and a_exp < max) SoftFloat.make(f, b_neg, a_exp - p, 0) else b
			6 => if (a_exp < max) SoftFloat.make(f, !a_neg, a_exp, b.bitwise_and(mask)) else b
			7 => b.bitwise_and(SoftFloat.sign_bit(f).bitwise_or(mask))
			8 => {
				target = (max - 1 + SoftFloat.bias(f).to_u64_wrap()).minus_wrap(a_exp) - (k % 2).to_u64()
				if (a_exp > 0 and a_exp < max and target > 0 and target < max) SoftFloat.make(f, b_neg, target, b.bitwise_and(mask)) else b
			}
			9 => {
				shifted = a_exp.to_i64_wrap() + (k % 64).to_i64() - 32
				if (a_exp > 0 and a_exp < max and shifted > 0 and shifted < max.to_i64_wrap()) SoftFloat.make(f, a_neg, shifted.to_u64_wrap(), a.bitwise_and(mask)) else b
			}
			_ => b
		}
	}

	model : Format, U64, U64 -> Obs
	model = |f, a, b| {
		q = SoftFloat.div(f, a, b)
		root = SoftFloat.sqrt(f, a)
		below = SoftFloat.below_zero(f, a)
		{
			plus: SoftFloat.add(f, a, b),
			minus: SoftFloat.sub(f, a, b),
			times: SoftFloat.mul(f, a, b),
			div_by: q,
			abs_diff: SoftFloat.abs(f, SoftFloat.sub(f, a, b)),
			div_trunc: SoftFloat.integral(f, q, Trunc),
			div_floor: SoftFloat.integral(f, q, Floor),
			rem: SoftFloat.rem(f, a, b),
			negate: SoftFloat.negate(f, a),
			abs: SoftFloat.abs(f, a),
			sqrt: if (below) Err(Skipped) else Ok(root),
			sqrt_try: if (below) Err(SqrtOfNegative) else Ok(root),
		}
	}

	same : Format, U64, U64 -> Bool
	same = |f, actual, expected| if (SoftFloat.is_nan(f, expected)) SoftFloat.is_nan(f, actual) else actual == expected

	same_try : Format, Try(U64, _), Try(U64, _) -> Bool
	same_try = |f, actual, expected|
		match (actual, expected) {
			(Ok(x), Ok(y)) => same(f, x, y)
			(Err(_), Err(_)) => Bool.True
			_ => Bool.False
		}

	## Compare in a fixed order, so a fault in one operation names it.
	judge : Format, Obs, Obs, U64 -> Failure
	judge = |f, e, o, allocations|
		if allocations != 0 {
			Allocated
		} else if !same(f, o.plus, e.plus) {
			WrongPlus
		} else if !same(f, o.minus, e.minus) {
			WrongMinus
		} else if !same(f, o.times, e.times) {
			WrongTimes
		} else if !same(f, o.div_by, e.div_by) {
			WrongDiv
		} else if !same(f, o.abs_diff, e.abs_diff) {
			WrongAbsDiff
		} else if !same(f, o.div_trunc, e.div_trunc) {
			WrongDivTrunc
		} else if !same(f, o.div_floor, e.div_floor) {
			WrongDivFloor
		} else if !same(f, o.rem, e.rem) {
			WrongRem
		} else if !same(f, o.negate, e.negate) {
			WrongNegate
		} else if !same(f, o.abs, e.abs) {
			WrongAbs
		} else if !same_try(f, o.sqrt, e.sqrt) {
			WrongSqrt
		} else if !same_try(f, o.sqrt_try, e.sqrt_try) {
			WrongSqrtTry
		} else {
			Correct
		}

	inject : Obs, Field, U64 -> Obs
	inject = |o, field, v|
		match field {
			Plus => { ..o, plus: v }
			Minus => { ..o, minus: v }
			Times => { ..o, times: v }
			Div => { ..o, div_by: v }
			AbsDiff => { ..o, abs_diff: v }
			DivTrunc => { ..o, div_trunc: v }
			DivFloor => { ..o, div_floor: v }
			Rem => { ..o, rem: v }
			Negate => { ..o, negate: v }
			Abs => { ..o, abs: v }
			Sqrt => { ..o, sqrt: Ok(v) }
			SqrtTryOk => { ..o, sqrt_try: Ok(v) }
			SqrtTryErr => { ..o, sqrt_try: Err(SqrtOfNegative) }
		}

	failure_of : Field -> Failure
	failure_of = |field|
		match field {
			Plus => WrongPlus
			Minus => WrongMinus
			Times => WrongTimes
			Div => WrongDiv
			AbsDiff => WrongAbsDiff
			DivTrunc => WrongDivTrunc
			DivFloor => WrongDivFloor
			Rem => WrongRem
			Negate => WrongNegate
			Abs => WrongAbs
			Sqrt => WrongSqrt
			SqrtTryOk => WrongSqrtTry
			SqrtTryErr => WrongSqrtTry
		}

	## A finite value from a sign, an unbiased exponent and the leading
	## fraction bits, e.g. 7.5 = 1.111b * 2^2 is `num(f, False, 2, 7, 3)`.
	num : Format, Bool, I64, U64, U8 -> U64
	num = |f, negative, exponent, fraction, width| SoftFloat.make(f, negative, (exponent + SoftFloat.bias(f)).to_u64_wrap(), fraction.shl_wrap(f.mant - width))

	fault : Str, Field, U64 -> Fault
	fault = |goal, field, value| { goal, field, value }

	## Named boundary cases. Each fault is a realistic defect's answer that
	## the judge must reject on this exact input.
	cases : Format -> List(Case)
	cases = |f| {
		pos = Bool.False
		neg = Bool.True
		one = num(f, pos, 0, 0, 0)
		two = num(f, pos, 1, 0, 0)
		three = num(f, pos, 1, 1, 1)
		four = num(f, pos, 2, 0, 0)
		half = num(f, pos, -1, 0, 0)
		nine = num(f, pos, 3, 1, 3)
		ten = num(f, pos, 3, 1, 2)
		tenth = SoftFloat.div(f, one, ten)
		ulp_half = num(f, pos, 0 - f.mant.to_i64() - 1, 0, 0)
		max = SoftFloat.max_biased(f)
		highest = SoftFloat.make(f, pos, max - 1, SoftFloat.mant_mask(f))
		least = SoftFloat.make(f, pos, 0, 1)
		largest_subnormal = SoftFloat.make(f, pos, 0, SoftFloat.mant_mask(f))
		least_normal = SoftFloat.make(f, pos, 1, 0)
		infinity = SoftFloat.inf(f, pos)
		nan = SoftFloat.nan(f)
		plus_zero = SoftFloat.zero(f, pos)
		minus_zero = SoftFloat.zero(f, neg)
		third = SoftFloat.div(f, one, three)
		root_two = SoftFloat.sqrt(f, two)
		five = num(f, pos, 2, 1, 2)
		tenth_up = SoftFloat.div(f, one, ten)
		[
			{ name: "tie to even", a: one, b: ulp_half, faults: [fault("mutant:ties-away", Plus, one + 1)] },
			{ name: "tie to odd neighbour", a: one + 1, b: ulp_half, faults: [fault("mutant:truncating-add", Plus, one + 1)] },
			{ name: "negative zeros", a: minus_zero, b: minus_zero, faults: [fault("mutant:lost-zero-sign", Plus, plus_zero), fault("mutant:abs-keeps-sign", Abs, minus_zero)] },
			{ name: "exact cancellation", a: one, b: one, faults: [fault("mutant:cancellation-negative-zero", Minus, minus_zero), fault("mutant:negate-noop", Negate, one)] },
			{ name: "gradual underflow", a: least_normal, b: half, faults: [fault("mutant:flush-to-zero", Times, plus_zero)] },
			{ name: "overflow", a: highest, b: two, faults: [fault("mutant:overflow-saturates", Times, highest)] },
			{ name: "sum overflow", a: highest, b: highest, faults: [fault("mutant:sum-saturates", Plus, highest), fault("mutant:difference-overflow-nan", Minus, nan)] },
			{ name: "NaN operand", a: nan, b: one, faults: [fault("mutant:nan-dropped", Plus, one), fault("mutant:sqrt-try-rejects-nan", SqrtTryErr, 0)] },
			{ name: "infinite difference", a: infinity, b: infinity, faults: [fault("mutant:inf-minus-inf-zero", Minus, plus_zero), fault("mutant:rem-of-inf-zero", Rem, plus_zero)] },
			{ name: "zero times infinity", a: plus_zero, b: infinity, faults: [fault("mutant:zero-times-inf-zero", Times, plus_zero)] },
			{ name: "divide by negative zero", a: one, b: minus_zero, faults: [fault("mutant:div-zero-sign", Div, infinity), fault("mutant:rem-by-zero-dividend", Rem, one)] },
			{ name: "one third", a: one, b: three, faults: [fault("mutant:div-one-ulp-low", Div, third - 1), fault("mutant:div-one-ulp-high", Div, third + 1)] },
			{ name: "root of two", a: two, b: one, faults: [fault("mutant:sqrt-one-ulp-low", Sqrt, root_two - 1), fault("mutant:sqrt-try-one-ulp-high", SqrtTryOk, root_two + 1)] },
			{ name: "negative zero root", a: minus_zero, b: one, faults: [fault("mutant:sqrt-loses-zero-sign", Sqrt, plus_zero), fault("mutant:sqrt-try-rejects-negative-zero", SqrtTryErr, 0), fault("mutant:trunc-zero-loses-sign", DivTrunc, plus_zero)] },
			{ name: "negative root", a: SoftFloat.negate(f, one), b: two, faults: [fault("mutant:sqrt-try-nan", SqrtTryOk, nan)] },
			{ name: "remainder sign", a: num(f, neg, 2, 3, 3), b: two, faults: [fault("mutant:rem-sign-of-divisor", Rem, half), fault("mutant:div-trunc-floors", DivTrunc, SoftFloat.negate(f, three)), fault("mutant:div-floor-truncates", DivFloor, SoftFloat.negate(f, two))] },
			{ name: "huge remainder gap", a: highest, b: three, faults: [fault("mutant:rem-overflows-to-nan", Rem, nan)] },
			{ name: "remainder by infinity", a: one, b: infinity, faults: [fault("mutant:rem-by-inf-nan", Rem, nan)] },
			{ name: "floor of rounded quotient", a: one, b: tenth, faults: [fault("mutant:div-floor-exact-quotient", DivFloor, nine)] },
			{ name: "negative fraction quotient", a: SoftFloat.negate(f, one), b: four, faults: [fault("mutant:trunc-loses-zero-sign", DivTrunc, plus_zero), fault("mutant:floor-toward-zero", DivFloor, minus_zero)] },
			{ name: "ordered distance", a: one, b: two, faults: [fault("mutant:abs-diff-signed", AbsDiff, SoftFloat.negate(f, one)), fault("mutant:minus-swapped", Minus, one)] },
			{ name: "subnormal sum", a: least, b: least, faults: [fault("mutant:subnormal-flush-sum", Plus, plus_zero), fault("mutant:subnormal-rem-flush", Rem, nan)] },
			{ name: "subnormal carry", a: largest_subnormal, b: least, faults: [fault("mutant:carry-lost", Plus, largest_subnormal)] },
			{ name: "least subnormal root", a: least, b: highest, faults: [fault("mutant:sqrt-flushes-input", Sqrt, plus_zero), fault("mutant:rem-small-by-huge-zero", Rem, plus_zero)] },
			{ name: "infinite root", a: infinity, b: plus_zero, faults: [fault("mutant:sqrt-inf-nan", Sqrt, nan)] },
			{ name: "reciprocal quotient", a: five, b: three, faults: [fault("mutant:div-by-reciprocal", Div, SoftFloat.mul(f, five, SoftFloat.div(f, one, three)))] },
			{ name: "product rounded up", a: tenth, b: three, faults: [fault("mutant:times-truncates", Times, SoftFloat.mul(f, tenth, three) - 1)] },
			{ name: "quotient rounded up", a: one, b: ten, faults: [fault("mutant:div-truncates", Div, tenth_up - 1)] },
			{ name: "subnormal quotient", a: least_normal, b: two, faults: [fault("mutant:div-flushes", Div, plus_zero)] },
			{ name: "negative zero minus zero", a: minus_zero, b: plus_zero, faults: [fault("mutant:abs-diff-keeps-negative-zero", AbsDiff, minus_zero), fault("mutant:sum-of-zeros-negative", Plus, minus_zero)] },
			{ name: "negative exact remainder", a: SoftFloat.negate(f, four), b: two, faults: [fault("mutant:rem-loses-zero-sign", Rem, plus_zero)] },
			{ name: "exact multiple remainder", a: highest, b: least, faults: [fault("mutant:rem-huge-gap-dividend", Rem, highest)] },
		]
	}

	## Known answers computed outside Roc (IEEE hardware), pinning the
	## model itself on a few inputs.
	goldens : Format -> List((Str, U64, U64))
	goldens = |f| {
		one = num(f, Bool.False, 0, 0, 0)
		two = num(f, Bool.False, 1, 0, 0)
		three = num(f, Bool.False, 1, 1, 1)
		ten = num(f, Bool.False, 3, 1, 2)
		tenth = SoftFloat.div(f, one, ten)
		fifth = SoftFloat.div(f, one, num(f, Bool.False, 2, 1, 2))
		highest = SoftFloat.make(f, Bool.False, SoftFloat.max_biased(f) - 1, SoftFloat.mant_mask(f))
		seventh = SoftFloat.div(f, one, num(f, Bool.False, 2, 3, 2))
		if f.mant == 52 {
			[
				("0.1 + 0.2", SoftFloat.add(f, tenth, fifth), 0x3FD3333333333334),
				("1 / 3", SoftFloat.div(f, one, three), 0x3FD5555555555555),
				("1 / 7", seventh, 0x3FC2492492492492),
				("sqrt 2", SoftFloat.sqrt(f, two), 0x3FF6A09E667F3BCD),
				("sqrt 3", SoftFloat.sqrt(f, three), 0x3FFBB67AE8584CAA),
				("0.1 * 3", SoftFloat.mul(f, tenth, three), 0x3FD3333333333334),
				("floor(1 / 0.1)", SoftFloat.integral(f, SoftFloat.div(f, one, tenth), Floor), 0x4024000000000000),
				("highest rem 3", SoftFloat.rem(f, highest, three), 0x4000000000000000),
			]
		} else {
			[
				("0.1 + 0.2", SoftFloat.add(f, tenth, fifth), 0x3E99999A),
				("1 / 3", SoftFloat.div(f, one, three), 0x3EAAAAAB),
				("1 / 7", seventh, 0x3E124925),
				("sqrt 2", SoftFloat.sqrt(f, two), 0x3FB504F3),
				("sqrt 3", SoftFloat.sqrt(f, three), 0x3FDDB3D7),
				("0.1 * 3", SoftFloat.mul(f, tenth, three), 0x3E99999A),
				("floor(1 / 0.1)", SoftFloat.integral(f, SoftFloat.div(f, one, tenth), Floor), 0x41200000),
				("highest rem 3", SoftFloat.rem(f, highest, three), 0),
			]
		}
	}

	goals : Format -> List(Str)
	goals = |f| {
		named = cases(f)
		["arithmetic", "negative root skipped", "mutant:allocates"]
			.concat(named.map(|c| c.name))
			.concat(named.map(|c| c.faults.map(|x| x.goal)).join())
	}

	## Check one observation against the model and run the named faults.
	verify! : Format, U64, U64, Obs, U64 => {}
	verify! = |f, a, b, actual, allocations| {
		for (label, got, want) in goldens(f) {
			if got != want {
				crash "soft-float model failed known answer ${label}: ${got.to_str()} != ${want.to_str()}"
			}
		}
		expected = model(f, a, b)
		failure = judge(f, expected, actual, allocations)
		if failure != Correct {
			crash "float arithmetic ${Str.inspect(failure)} for bits ${Str.inspect({ a, b })}: expected ${Str.inspect(expected)}, got ${Str.inspect(actual)}"
		}
		if expected.sqrt == Err(Skipped) {
			Star.mark!("negative root skipped")
		}
		for named in cases(f) {
			if named.a == a and named.b == b {
				Star.mark!(named.name)
				for x in named.faults {
					if judge(f, expected, inject(actual, x.field, x.value), 0) != failure_of(x.field) {
						crash "${x.goal} went undetected on ${named.name}"
					}
					Star.mark!(x.goal)
				}
			}
		}
		if judge(f, expected, actual, 1) != Allocated {
			crash "a heap allocation went undetected"
		}
		Star.mark!("mutant:allocates")
	}
}
