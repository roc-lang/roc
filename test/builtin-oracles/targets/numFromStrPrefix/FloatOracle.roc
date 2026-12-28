import NumText

## An exact rounding check that never converts the input to floating point.
## The digits are decimal for decimal input and binary for hexadecimal input.
## Each binary midpoint has a terminating representation in either base.
FloatOracle :: {}.{
	Format : { hidden : U64, bias : I64, fraction_bits : I64, infinity : U64, sign : U64 }
	f32 : Format
	f32 = { hidden: 8388608, bias: 127, fraction_bits: 23, infinity: 0x7f800000, sign: 0x80000000 }
	f64 : Format
	f64 = { hidden: 4503599627370496, bias: 1023, fraction_bits: 52, infinity: 0x7ff0000000000000, sign: 0x8000000000000000 }

	## The value is 0.digits * base^order. An empty list denotes zero.
	Number : { digits : List(U8), order : I64 }
	Comparison : [Less, Equal, Greater]
	Failure : [Correct, Syntax, Overflow, WrongSign, WrongSpecial, RejectedFinite, WrongRounding]

	## Convert the validated coefficient to a sequence of digits. Exponent
	## saturation in NumText is far outside the possible range of a finite
	## nonzero result on a bounded input.
	coefficient : List(U8), Bool -> Number
	coefficient = |bytes, hex| {
		start = NumText.sign_len(bytes) + (if (hex) 2 else 0)
		mantissa = NumText.mantissa(bytes, start, if (hex) 16 else 10)
		exponent = NumText.exponent(bytes, mantissa.end, if (hex) 'p' else 'e')
		var $digits = []
		var $point = 0.I64
		var $fraction = Bool.False
		for c in bytes.sublist({ start, len: mantissa.end - start }) {
			if c == '.' {
				$fraction = Bool.True
			} else if c != '_' {
				d = NumText.digit_value(c).to_u8_wrap()
				if hex {
					$digits = $digits.concat([d // 8, (d // 4) % 2, (d // 2) % 2, d % 2])
				} else {
					$digits = $digits.append(d)
				}
				if !$fraction {
					$point = $digits.len().to_i64_wrap()
				}
			}
		}
		offset = $digits.find_first_index(|d| d != 0) ?? $digits.len()
		{ digits: $digits.drop_first(offset), order: $point - offset.to_i64_wrap() + NumText.signed_exponent(exponent) }
	}

	## Little-endian arbitrary precision operations used only by the model.
	digits : U64, U64 -> List(U8)
	digits = |n, radix| {
		var $remaining = n
		var $out = []
		while $remaining != 0 {
			$out = $out.append(($remaining % radix).to_u8_wrap())
			$remaining = $remaining // radix
		}
		$out
	}

	times : List(U8), U64 -> List(U8)
	times = |input, multiplier| {
		var $out = List.with_capacity(input.len() + 16)
		var $carry = 0.U64
		for d in input {
			product = d.to_u64() * multiplier + $carry
			$out = $out.append((product % 10).to_u8_wrap())
			$carry = product // 10
		}
		$out.concat(digits($carry, 10))
	}

	## For lower = m*2^e, its upper midpoint is (2m+1)*2^(e-1).
	## This includes zero and subnormals. The last midpoint is the
	## threshold for overflow to infinity.
	midpoint : Format, U64, Bool -> Number
	midpoint = |fmt, lower, hex| {
		field = lower // fmt.hidden
		m = lower % fmt.hidden + (if (field == 0) 0 else fmt.hidden)
		e = U64.max(1, field).to_i64_wrap() - fmt.bias - fmt.fraction_bits - 1
		if hex {
			binary = digits(2 * m + 1, 2).rev()
			return { digits: binary, order: binary.len().to_i64_wrap() + e }
		}
		# For e < 0 use 2^e = 5^(-e) * 10^e. At most 20 factors
		# per multiplication keeps even 10 * 5^20 inside U64.
		var $decimal = digits(2 * m + 1, 10)
		var $left = if (e < 0) -e else e
		while $left > 0 {
			var $factor = 1.U64
			var $n = I64.min($left, 20)
			$left = $left - $n
			while $n > 0 {
				$factor = $factor * (if (e < 0) 5 else 2)
				$n = $n - 1
			}
			$decimal = times($decimal, $factor)
		}
		{ digits: $decimal.rev(), order: $decimal.len().to_i64_wrap() + I64.min(e, 0) }
	}

	## A midpoint is always strictly positive. Compare most significant
	## digits first and pad the shorter sequence with zeros.
	compare : Number, Number -> Comparison
	compare = |input, bound| {
		if input.digits.is_empty() or input.order < bound.order {
			return Less
		}
		if input.order > bound.order {
			return Greater
		}
		for i in (0.U64).until(U64.max(input.digits.len(), bound.digits.len())) {
			a = NumText.at(input.digits, i)
			b = NumText.at(bound.digits, i)
			if a < b {
				return Less
			}
			if a > b {
				return Greater
			}
		}
		Equal
	}

	judge : Format, List(U8), Try(U64, [BadNumStr]) -> Failure
	judge = |fmt, bytes, parsed| {
		token = NumText.float_token(bytes)
		if token.len == 0 or token.len != bytes.len() {
			return if (parsed == Err(BadNumStr)) Correct else Syntax
		}
		sign = if (NumText.at(bytes, 0) == '-') fmt.sign else 0
		if token.special {
			nan = NumText.at(bytes, NumText.sign_len(bytes)).bitwise_or(32) == 'n'
			# to_bits canonicalizes every NaN, including negative NaNs.
			special = fmt.infinity + (if (nan) fmt.hidden // 2 else sign)
			return if (parsed == Ok(special)) Correct else WrongSpecial
		}
		input = coefficient(bytes, token.hex)
		match parsed {
			Err(BadNumStr) => {
				overflows = compare(input, midpoint(fmt, fmt.infinity - 1, token.hex)) != Less
				if (overflows) Correct else RejectedFinite
			}
			Ok(bits) => {
				if bits.bitwise_and(fmt.sign) != sign {
					return WrongSign
				}
				magnitude = bits - sign
				if magnitude >= fmt.infinity {
					return Overflow
				}
				# Round ties to even. Both bounding midpoints belong to
				# this representation iff its low bit is zero.
				odd = magnitude % 2 == 1
				if magnitude != 0 {
					left = compare(input, midpoint(fmt, magnitude - 1, token.hex))
					if left == Less or (odd and left == Equal) {
						return WrongRounding
					}
				}
				right = compare(input, midpoint(fmt, magnitude, token.hex))
				if (right == Greater or (odd and right == Equal)) WrongRounding else Correct
			}
		}
	}
}
