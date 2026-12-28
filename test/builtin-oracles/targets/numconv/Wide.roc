## An exact integer model for every builtin integer width. A value is a sign
## and a 128-bit magnitude, so it holds every value of every integer type.
## Values move between this model and the typed integers bit by bit, with
## shifts and masks, never through a conversion builtin.
Wide :: {}.{
	Value : { neg : Bool, mag : U128 }
	Type : { name : Str, width : U8, signed : Bool }

	u8 : Type
	u8 = { name: "U8", width: 8, signed: False }
	i8 : Type
	i8 = { name: "I8", width: 8, signed: True }
	u16 : Type
	u16 = { name: "U16", width: 16, signed: False }
	i16 : Type
	i16 = { name: "I16", width: 16, signed: True }
	u32 : Type
	u32 = { name: "U32", width: 32, signed: False }
	i32 : Type
	i32 = { name: "I32", width: 32, signed: True }
	u64 : Type
	u64 = { name: "U64", width: 64, signed: False }
	i64 : Type
	i64 = { name: "I64", width: 64, signed: True }
	u128 : Type
	u128 = { name: "U128", width: 128, signed: False }
	i128 : Type
	i128 = { name: "I128", width: 128, signed: True }

	types : List(Type)
	types = [u8, i8, u16, i16, u32, i32, u64, i64, u128, i128]

	zero : Value
	zero = { neg: Bool.False, mag: 0 }

	## Zero is never negative, so structural equality is value equality.
	value : Bool, U128 -> Value
	value = |neg, mag| { neg: neg and mag != 0, mag }

	small : I64 -> Value
	small = |n| {
		var $mag = 0.U128
		m = if (n < 0) (0.I64).minus_wrap(n) else n
		for k in (0.U8).until(64) {
			if m.shr_zf_wrap(k).bitwise_and(1) == 1 {
				$mag = $mag.bitwise_or((1.U128).shl_wrap(k))
			}
		}
		value(n < 0, $mag)
	}

	mask : U8 -> U128
	mask = |width| if (width >= 128) U128.highest else (1.U128).shl_wrap(width) - 1

	bit : U128, U8 -> Bool
	bit = |p, k| p.shr_zf_wrap(k).bitwise_and(1) == 1

	## Two's complement modulo 2^128.
	pattern : Value -> U128
	pattern = |v| if (v.neg) (0.U128).minus_wrap(v.mag) else v.mag

	## Read the low `width` bits of a pattern as a value of the type.
	from_pattern : U128, Type -> Value
	from_pattern = |p, t| {
		b = p.bitwise_and(mask(t.width))
		if t.signed and bit(b, t.width - 1) {
			value(Bool.True, (0.U128).minus_wrap(b).bitwise_and(mask(t.width)))
		} else {
			value(Bool.False, b)
		}
	}

	max : Type -> Value
	max = |t| value(Bool.False, mask(if (t.signed) t.width - 1 else t.width))

	min : Type -> Value
	min = |t| if (t.signed) value(Bool.True, (1.U128).shl_wrap(t.width - 1)) else zero

	fits : Value, Type -> Bool
	fits = |v, t|
		if t.signed {
			half = (1.U128).shl_wrap(t.width - 1)
			if (v.neg) v.mag <= half else v.mag < half
		} else {
			!v.neg and v.mag <= mask(t.width)
		}

	## The value of the low `width` bits of the two's complement pattern.
	wrap : Value, Type -> Value
	wrap = |v, t| from_pattern(pattern(v), t)

	saturate : Value, Type -> Value
	saturate = |v, t|
		if fits(v, t) {
			v
		} else if v.neg {
			min(t)
		} else {
			max(t)
		}

	## Every type that holds all values of `from` also holds this one.
	contains : Type, Type -> Bool
	contains = |outer, inner| fits(min(inner), outer) and fits(max(inner), outer)

	compare : Value, Value -> [Less, Equal, Greater]
	compare = |a, b|
		if a.neg != b.neg {
			if (a.neg) Less else Greater
		} else if a.mag == b.mag {
			Equal
		} else if (a.mag < b.mag) != a.neg {
			Less
		} else {
			Greater
		}

	negate : Value -> Value
	negate = |v| value(!v.neg, v.mag)

	## Exact sum. The model never needs magnitudes at or beyond 2^128.
	add : Value, Value -> Value
	add = |a, b|
		if a.neg == b.neg {
			value(a.neg, a.mag + b.mag)
		} else if a.mag >= b.mag {
			value(a.neg, a.mag - b.mag)
		} else {
			value(b.neg, b.mag - a.mag)
		}

	## Read any integer bit by bit. `one` is the type's own literal one.
	decode : a, a, Type -> Value
		where [a.shr_zf_wrap : a, U8 -> a, a.bitwise_and : a, a -> a, a.is_eq : a, a -> Bool]
	decode = |x, one, t| {
		var $p = 0.U128
		for k in (0.U8).until(t.width) {
			if x.shr_zf_wrap(k).bitwise_and(one) == one {
				$p = $p.bitwise_or((1.U128).shl_wrap(k))
			}
		}
		from_pattern($p, t)
	}

	## Build an integer from the low bits of a pattern.
	encode : U128, a, a, Type -> a
		where [a.shl_wrap : a, U8 -> a, a.bitwise_or : a, a -> a]
	encode = |p, zero_value, one, t| {
		var $x = zero_value
		for k in (0.U8).until(t.width) {
			if bit(p, k) {
				$x = $x.bitwise_or(one.shl_wrap(k))
			}
		}
		$x
	}

	of_u8 : U8 -> Value
	of_u8 = |x| decode(x, 1, u8)
	of_i8 : I8 -> Value
	of_i8 = |x| decode(x, 1, i8)
	of_u16 : U16 -> Value
	of_u16 = |x| decode(x, 1, u16)
	of_i16 : I16 -> Value
	of_i16 = |x| decode(x, 1, i16)
	of_u32 : U32 -> Value
	of_u32 = |x| decode(x, 1, u32)
	of_i32 : I32 -> Value
	of_i32 = |x| decode(x, 1, i32)
	of_u64 : U64 -> Value
	of_u64 = |x| decode(x, 1, u64)
	of_i64 : I64 -> Value
	of_i64 = |x| decode(x, 1, i64)
	of_u128 : U128 -> Value
	of_u128 = |x| decode(x, 1, u128)
	of_i128 : I128 -> Value
	of_i128 = |x| decode(x, 1, i128)

	to_u8 : Value -> U8
	to_u8 = |v| encode(pattern(v), 0, 1, u8)
	to_i8 : Value -> I8
	to_i8 = |v| encode(pattern(v), 0, 1, i8)
	to_u16 : Value -> U16
	to_u16 = |v| encode(pattern(v), 0, 1, u16)
	to_i16 : Value -> I16
	to_i16 = |v| encode(pattern(v), 0, 1, i16)
	to_u32 : Value -> U32
	to_u32 = |v| encode(pattern(v), 0, 1, u32)
	to_i32 : Value -> I32
	to_i32 = |v| encode(pattern(v), 0, 1, i32)
	to_u64 : Value -> U64
	to_u64 = |v| encode(pattern(v), 0, 1, u64)
	to_i64 : Value -> I64
	to_i64 = |v| encode(pattern(v), 0, 1, i64)
	to_u128 : Value -> U128
	to_u128 = |v| encode(pattern(v), 0, 1, u128)
	to_i128 : Value -> I128
	to_i128 = |v| encode(pattern(v), 0, 1, i128)

	## Pack two U64 halves without a conversion builtin.
	join : U64, U64 -> U128
	join = |hi, lo| {
		var $p = 0.U128
		for k in (0.U8).until(64) {
			if lo.shr_zf_wrap(k).bitwise_and(1) == 1 {
				$p = $p.bitwise_or((1.U128).shl_wrap(k))
			}
			if hi.shr_zf_wrap(k).bitwise_and(1) == 1 {
				$p = $p.bitwise_or((1.U128).shl_wrap(k + 64))
			}
		}
		$p
	}

	## Decimal digits of a magnitude, most significant first, from U128
	## division only.
	digits : U128 -> List(U8)
	digits = |mag| {
		var $rest = mag
		var $out = []
		while $rest != 0 {
			d = $rest % 10
			var $digit = 0.U8
			for k in (0.U8).until(4) {
				if bit(d, k) {
					$digit = $digit.bitwise_or((1.U8).shl_wrap(k))
				}
			}
			$out = $out.append($digit)
			$rest = $rest // 10
		}
		if ($out.is_empty()) [0] else $out.rev()
	}

	## Independent decimal text: an optional `-` and the digits.
	text : Value -> List(U8)
	text = |v| {
		sign = if (v.neg) ['-'] else []
		sign.concat(digits(v.mag).map(|d| d + '0'))
	}

	show : Value -> Str
	show = |v| Str.from_utf8(text(v)) ?? "<invalid>"
}
