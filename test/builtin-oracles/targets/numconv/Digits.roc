import Exact
import FloatText

## An exact decimal value from base-10 digits, and the checks that the
## digit and numeral conversions share: whether a value is a whole number
## below 2^128, its `Dec` attos, and whether a float is its correctly
## rounded value.
Digits :: {}.{

	## An exact decimal `significand * 10^exponent`, without trailing zeros.
	Decimal : { significand : Exact.Big, exponent : I64 }

	## The value of digit lists, or why there is none.
	decimal : List(U8), List(U8) -> Try(Decimal, [Invalid, Empty])
	decimal = |whole, fraction| {
		if whole.any(|d| d > 9) or fraction.any(|d| d > 9) {
			return Err(Invalid)
		}
		if whole.is_empty() and fraction.is_empty() {
			return Err(Empty)
		}
		var $s = []
		var $pending = 0.U64
		for d in whole.concat(fraction) {
			if d == 0 {
				$pending = $pending + 1
			} else {
				$s = Exact.plus_small(Exact.times_pow10($s, $pending + 1), d.to_u64())
				$pending = 0
			}
		}
		exponent = if ($s.is_empty()) 0 else $pending.to_i64_wrap() - fraction.len().to_i64_wrap()
		Ok({ significand: $s, exponent })
	}

	is_zero : Decimal -> Bool
	is_zero = |x| Exact.trim(x.significand).is_empty()

	## The exact integer value, if it is whole and below 2^128.
	whole_value : Decimal -> Try(U128, [OutOfRange])
	whole_value = |x| {
		if x.exponent < 0 {
			return Err(OutOfRange)
		}
		# 10^39 already exceeds 2^128.
		if !is_zero(x) and x.exponent > 39 {
			return Err(OutOfRange)
		}
		Exact.to_u128(Exact.times_pow10(x.significand, x.exponent.to_u64_wrap())).map_err(|_| OutOfRange)
	}

	## The `Dec` attos of an exact value, if representable.
	attos : Decimal -> Try(U128, [OutOfRange])
	attos = |x| {
		if is_zero(x) {
			return Ok(0)
		}
		if x.exponent < -18 {
			return Err(OutOfRange)
		}
		a = whole_value({ significand: x.significand, exponent: x.exponent + 18 }) ?? return Err(OutOfRange)
		if (a > 0x7FFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF) Err(OutOfRange) else Ok(a)
	}

	## The magnitude in attos of a `Dec` with this sign, if representable:
	## a negative `Dec` reaches one atto further.
	attos_limit : Decimal, Bool -> Try(U128, [OutOfRange])
	attos_limit = |x, neg| {
		if is_zero(x) {
			return Ok(0)
		}
		if x.exponent < -18 {
			return Err(OutOfRange)
		}
		a = whole_value({ significand: x.significand, exponent: x.exponent + 18 }) ?? return Err(OutOfRange)
		limit = if (neg) 0x8000_0000_0000_0000_0000_0000_0000_0000 else 0x7FFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF_FFFF
		if (a > limit) Err(OutOfRange) else Ok(a)
	}

	## Whether a float result is the correctly rounded value of `x`.
	Verdict : [Correct, WrongValue, MissedOverflow, SpuriousOverflow]

	judge_float : Try(Decimal, [Invalid, Empty]), Try(U64, [OutOfRange]), Exact.Fmt -> Verdict
	judge_float = |want, got, fmt| match want {
		Err(_) => if (got == Err(OutOfRange)) Correct else WrongValue
		Ok(x) => {
			largest = Exact.infinity(Bool.False, fmt) - 1
			top = match Exact.classify(largest, fmt) {
				Num(f) => FloatText.interval(f, fmt)
				_ => crash "the largest finite float is finite"
			}
			overflows = !is_zero(x) and Exact.compare_scaled(x.significand, x.exponent, top.hi, top.hi_e) != Less
			match got {
				Err(_) => if (overflows) Correct else SpuriousOverflow
				Ok(_) if overflows => MissedOverflow
				Ok(bits) => match Exact.classify(bits, fmt) {
					Num(f) if !f.neg and f.m == 0 => {
						# Zero, for a value at most half the smallest subnormal.
						least = 1 - fmt.bias - fmt.frac.to_i64()
						if (is_zero(x) or Exact.compare_scaled(x.significand, x.exponent, 1, least - 1) != Greater) Correct else WrongValue
					}
					Num(f) if !f.neg => if (!is_zero(x) and FloatText.inside_big(FloatText.interval(f, fmt), x.significand, x.exponent)) Correct else WrongValue
					_ => WrongValue
				}
			}
		}
	}
}
