import Exact
import Wide

## The contract of float `to_str`, decided exactly from the float's bits.
## A finite nonzero value prints the shortest decimal that rounds back to
## it, choosing the candidate closest to the exact value. The digits are in
## positional notation when the decimal point falls within the 16 digits
## before them or within three zeros after the point, and in scientific
## notation (`d.ddde-x`) otherwise. NaN prints `nan`; zero and infinity keep
## their sign.
FloatText :: {}.{

	## `(-1)^neg * digits * 10^exp` with no trailing zeros in `digits`.
	Decimal : { neg : Bool, digits : U128, exp : I64 }

	Verdict : [Correct, Malformed, NotCanonical, NotRoundTrip, NotShortest, NotClosest]

	digit : U8 -> Try(U128, [NotDigit])
	digit = |c| if (c >= '0' and c <= '9') Ok((c - '0').to_u128()) else Err(NotDigit)

	## Read any `[-]digits[.digits][e[-]digits]`, normalizing trailing zeros.
	parse : List(U8) -> Try(Decimal, [Malformed])
	parse = |bytes| {
		neg = bytes.first() == Ok('-')
		var $i = if (neg) 1 else 0
		var $digits = 0.U128
		var $count = 0.U64
		var $scale = 0.I64
		var $seen_point = Bool.False
		var $seen_digit = Bool.False
		while $i < bytes.len() and bytes.get($i) != Ok('e') {
			c = bytes.get($i) ?? 0
			if c == '.' and !$seen_point {
				$seen_point = Bool.True
			} else {
				d = match digit(c) {
					Ok(value) => value
					Err(_) => return Err(Malformed)
				}
				$seen_digit = Bool.True
				if $digits != 0 or d != 0 {
					$count = $count + 1
				}
				if $count > 30 {
					return Err(Malformed)
				}
				$digits = $digits * 10 + d
				if $seen_point {
					$scale = $scale - 1
				}
			}
			$i = $i + 1
		}
		if !$seen_digit {
			return Err(Malformed)
		}
		var $exponent = 0.I64
		if $i < bytes.len() {
			$i = $i + 1
			exp_neg = bytes.get($i) == Ok('-')
			if exp_neg {
				$i = $i + 1
			}
			if $i >= bytes.len() {
				return Err(Malformed)
			}
			while $i < bytes.len() {
				d = match digit(bytes.get($i) ?? 0) {
					Ok(value) => value
					Err(_) => return Err(Malformed)
				}
				$exponent = $exponent * 10 + d.to_i64_wrap()
				if $exponent > 10000 {
					return Err(Malformed)
				}
				$i = $i + 1
			}
			if exp_neg {
				$exponent = 0 - $exponent
			}
		}
		var $d = $digits
		var $e = $scale + $exponent
		while $d != 0 and $d % 10 == 0 {
			$d = $d // 10
			$e = $e + 1
		}
		Ok({ neg, digits: $d, exp: $e })
	}

	## The one accepted spelling of a decimal.
	render : Decimal -> List(U8)
	render = |x| {
		ds = Wide.text(Wide.value(Bool.False, x.digits))
		n = ds.len().to_i64_wrap()
		point = x.exp + n
		sign = if (x.neg) ['-'] else []
		body = if point > 16 or point <= -4 {
			rest = if (n > 1) ['.'].concat(ds.drop_first(1)) else []
			e = point - 1
			exp_text = Wide.text(Wide.value(e < 0, (if (e < 0) 0 - e else e).to_u128_wrap()))
			ds.take_first(1).concat(rest).append('e').concat(exp_text)
		} else if point <= 0 {
			['0', '.'].concat(List.repeat('0', (0 - point).to_u64_wrap())).concat(ds)
		} else if point >= n {
			ds.concat(List.repeat('0', (point - n).to_u64_wrap()))
		} else {
			cut = point.to_u64_wrap()
			ds.take_first(cut).append('.').concat(ds.drop_first(cut))
		}
		sign.concat(body)
	}

	## The decimals that round to `f`: `[lo, hi]` as `n * 2^e` bounds, closed
	## when the significand is even (ties go to it).
	Interval : { lo : U128, lo_e : I64, hi : U128, hi_e : I64, closed : Bool }

	interval : Exact.Finite, Exact.Fmt -> Interval
	interval = |f, fmt| {
		m = f.m.to_u128()
		hidden = (1.U128).shl_wrap(fmt.frac)
		# At the bottom of a binade the gap below is half the gap above.
		narrow = m == hidden and f.e > 1 - fmt.bias - fmt.frac.to_i64()
		{
			lo: if (narrow) 4 * m - 1 else 2 * m - 1,
			lo_e: if (narrow) f.e - 2 else f.e - 1,
			hi: 2 * m + 1,
			hi_e: f.e - 1,
			closed: m % 2 == 0,
		}
	}

	inside : Interval, U128, I64 -> Bool
	inside = |iv, d, k| inside_big(iv, Exact.big(d), k)

	inside_big : Interval, Exact.Big, I64 -> Bool
	inside_big = |iv, d, k| {
		above = Exact.compare_scaled(d, k, iv.lo, iv.lo_e)
		below = Exact.compare_scaled(d, k, iv.hi, iv.hi_e)
		low_ok = above == Greater or (iv.closed and above == Equal)
		high_ok = below == Less or (iv.closed and below == Equal)
		low_ok and high_ok
	}

	## Judge text that `to_str` returned for the bits.
	judge : U64, Exact.Fmt, List(U8) -> Verdict
	judge = |bits, fmt, bytes| match Exact.classify(bits, fmt) {
		Nan => if (bytes == ['n', 'a', 'n']) Correct else Malformed
		Inf(neg) => if (bytes == (if (neg) ['-', 'i', 'n', 'f'] else ['i', 'n', 'f'])) Correct else Malformed
		Num(f) if f.m == 0 => if (bytes == (if (f.neg) ['-', '0'] else ['0'])) Correct else Malformed
		Num(f) => match parse(bytes) {
			Err(_) => Malformed
			Ok(x) => {
				if x.neg != f.neg or x.digits == 0 {
					return NotRoundTrip
				}
				if render(x) != bytes {
					return NotCanonical
				}
				iv = interval(f, fmt)
				if !inside(iv, x.digits, x.exp) {
					return NotRoundTrip
				}
				# No multiple of 10^(exp + 1) rounds to the value: the digits
				# are as few as possible.
				shorter = x.digits // 10
				if inside(iv, shorter, x.exp + 1) or inside(iv, shorter + 1, x.exp + 1) {
					return NotShortest
				}
				# Neither neighbour with as many digits is strictly closer.
				# The value is m * 2^e, so twice it is m * 2^(e + 1).
				m = f.m.to_u128()
				up = inside(iv, x.digits + 1, x.exp) and Exact.compare(2 * x.digits + 1, x.exp, m, f.e + 1) == Less
				down = x.digits > 1 and inside(iv, x.digits - 1, x.exp) and Exact.compare(2 * x.digits - 1, x.exp, m, f.e + 1) == Greater
				if (up or down) NotClosest else Correct
			}
		}
	}
}
