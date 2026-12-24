import pf.Fuzz
import Limb

## An exact model of `Dec` as a count of attos (10^-18). Every result is
## computed from magnitudes with `Limb`'s 256-bit arithmetic and the sign
## rule, never with the `Dec` builtins under test.
DecModel :: {}.{

	## One generated `Dec`, before it is decoded into attos.
	Piece : { kind : U8, hi : U64, lo : U64 }

	scale : U128
	scale = 1_000_000_000_000_000_000

	scale_i : I128
	scale_i = 1_000_000_000_000_000_000

	highest : I128
	highest = I128.highest

	lowest : I128
	lowest = I128.lowest

	piece : Fuzz.Generator(Piece)
	piece = { kind: Fuzz.u8_in(0, 7), hi: Fuzz.u64, lo: Fuzz.u64 }.Fuzz

	## Values where fixed-point arithmetic changes behaviour: zero, one atto,
	## one, a half, and both bounds with their neighbours.
	boundaries : List(I128)
	boundaries = [
		0,
		1,
		-1,
		scale_i,
		-scale_i,
		scale_i // 2,
		-(scale_i // 2),
		highest,
		lowest,
		highest - 1,
		lowest + 1,
		highest // 2,
		lowest // 2,
		3,
		-3,
		scale_i - 1,
		scale_i + 1,
		2 * scale_i,
		-2 * scale_i,
		10 * scale_i,
	]

	pow10 : U64 -> I128
	pow10 = |n| if (n == 0) 1 else 10 * pow10(n - 1)

	raw : U64, U64 -> I128
	raw = |hi, lo| I128.bitwise_or(I128.shl_wrap(hi.to_i128(), 64), lo.to_i128())

	negative_if : Bool, I128 -> I128
	negative_if = |flip, x| if (flip and x != lowest) 0 - x else x

	## Compose a value from a kind and two raw words: a boundary, arbitrary
	## bits, a small whole number, a short decimal, a pure fraction, a power
	## of ten, a large whole number, or a value next to a half.
	attos : Piece -> I128
	attos = |{ kind, hi, lo }| {
		flip = hi.bitwise_and(1) == 1
		match kind {
			0 => boundaries.get(lo % boundaries.len()) ?? 0
			1 => raw(hi, lo)
			2 => lo.to_i16_wrap().to_i128() * scale_i
			3 => lo.to_i32_wrap().to_i128() * 100_000_000_000_000
			4 => negative_if(flip, (lo % 1_000_000_000_000_000_000).to_i128())
			5 => negative_if(flip, pow10(lo % 39))
			6 => I128.div_trunc_by(raw(hi, lo), scale_i) * scale_i
			_ => {
				whole = lo.to_i32_wrap().to_i128() * scale_i
				offset = (hi % 3).to_i128() - 1
				negative_if(flip, whole + scale_i // 2 + offset)
			}
		}
	}

	## Tie the second value to the first, so sums, products and quotients
	## land next to the overflow bounds and quotients next to whole numbers.
	related : Piece, Piece, U8, I8 -> (I128, I128)
	related = |a, b, relation, nudge| {
		x = attos(a)
		free = attos(b)
		n = nudge.to_i128()
		y = match relation {
			0 => free
			1 => x
			2 => if (x == lowest) free else 0 - x
			3 => x.plus_wrap(n)
			# The sum lands within a nudge of either bound.
			4 => highest.minus_wrap(x).plus_wrap(n)
			5 => lowest.minus_wrap(x).plus_wrap(n)
			# The product lands within a nudge of the bound: y ~ 2^127 / x.
			6 => {
				whole = I128.div_trunc_by(x, scale_i)
				if (whole == 0) free else I128.div_trunc_by(highest, whole).plus_wrap(n)
			}
			_ => free
		}
		# A dividend a few attos past a whole multiple of the divisor: the
		# quotient's fraction lies beyond 18 places whenever |y| > |nudge|.
		if relation == 7 and y != 0 {
			multiple = I128.div_trunc_by(x, scale_i).times_wrap(y)
			(multiple.plus_wrap(n), y)
		} else {
			(x, y)
		}
	}

	## A sum or difference: overflow exactly when both inputs of a sum share
	## a sign that the wrapped result lacks.
	sum : I128, I128 -> Try(I128, [Overflow])
	sum = |a, b| {
		s = a.plus_wrap(b)
		overflowed = (a < 0) == (b < 0) and (s < 0) != (a < 0)
		if (overflowed) Err(Overflow) else Ok(s)
	}

	difference : I128, I128 -> Try(I128, [Overflow])
	difference = |a, b| {
		d = a.minus_wrap(b)
		overflowed = (a < 0) != (b < 0) and (d < 0) != (a < 0)
		if (overflowed) Err(Overflow) else Ok(d)
	}

	## The exact product rescaled by 10^18, truncated toward zero.
	product : I128, I128 -> Try(I128, [Overflow])
	product = |a, b| {
		exact = Limb.mul(Limb.magnitude(a), Limb.magnitude(b))
		Limb.signed((a < 0) != (b < 0), Limb.div(exact, scale).quotient)
	}

	## The exact quotient a / b to 18 places, truncated toward zero.
	quotient : I128, I128 -> Try(I128, [Overflow, DivByZero])
	quotient = |a, b|
		if b == 0 {
			Err(DivByZero)
		} else {
			numerator = Limb.mul(Limb.magnitude(a), scale)
			match Limb.signed((a < 0) != (b < 0), Limb.div(numerator, Limb.magnitude(b)).quotient) {
				Ok(q) => Ok(q)
				Err(Overflow) => Err(Overflow)
			}
		}

	## The whole-number quotient of a / b in attos, rounded toward zero or
	## toward negative infinity. The ratio of two attos counts is the ratio of
	## the two `Dec` values, so no rescaling is involved.
	whole_quotient : I128, I128, [Trunc, Floor] -> Try(I128, [Overflow, DivByZero])
	whole_quotient = |a, b, mode|
		if b == 0 {
			Err(DivByZero)
		} else {
			parts = Limb.div(Limb.from(Limb.magnitude(a)), Limb.magnitude(b))
			negative = (a < 0) != (b < 0)
			bump = if (mode == Floor and negative and parts.remainder != 0) 1 else 0
			magnitude = Limb.add(parts.quotient, Limb.from(bump))
			if magnitude.hi != 0 {
				Err(Overflow)
			} else {
				match Limb.signed(negative, Limb.mul(magnitude.lo, scale)) {
					Ok(q) => Ok(q)
					Err(Overflow) => Err(Overflow)
				}
			}
		}

	## The truncated remainder carries the sign of the dividend.
	remainder : I128, I128 -> Try(I128, [DivByZero])
	remainder = |a, b|
		if b == 0 {
			Err(DivByZero)
		} else {
			r = Limb.div(Limb.from(Limb.magnitude(a)), Limb.magnitude(b)).remainder
			# The remainder is below |b| <= 2^127, so it always fits.
			Ok(if (a < 0) 0 - r.to_i128_wrap() else r.to_i128_wrap())
		}

	## Saturate an exact result toward the bound on the side of its sign.
	saturate : Try(I128, [Overflow]), Bool -> I128
	saturate = |result, negative|
		match result {
			Ok(x) => x
			Err(Overflow) => if (negative) lowest else highest
		}
}
