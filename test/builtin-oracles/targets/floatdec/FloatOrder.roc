import pf.Fuzz
import pf.Star
import Limb

## A bit-level model of IEEE 754 classification and ordering for both float
## widths. Inputs are generated as raw bit patterns (an F32 pattern sits in
## the low 32 bits), so the model sees every NaN payload and sign exactly as
## the builtin receives it. Results come back through `to_bits`, which
## canonicalizes NaN, so a NaN result is compared by class only.
FloatOrder :: {}.{
	Format : { exponent : U8, fraction : U8 }

	single : Format
	single = { exponent: 8, fraction: 23 }

	double : Format
	double = { exponent: 11, fraction: 52 }

	Piece : { kind : U8, raw : U64 }

	piece : Fuzz.Generator(Piece)
	piece = { kind: Fuzz.u8_in(0, 3), raw: Fuzz.u64 }.Fuzz

	one_bits : U64 -> U64
	one_bits = |n| if (n == 0) 0 else (1.U64).shl_wrap(n.to_u8_wrap()).minus_wrap(1)

	sign_bit : Format -> U64
	sign_bit = |fmt| (1.U64).shl_wrap(fmt.exponent + fmt.fraction)

	exponent_mask : Format -> U64
	exponent_mask = |fmt| one_bits(fmt.exponent.to_u64()).shl_wrap(fmt.fraction)

	fraction_mask : Format -> U64
	fraction_mask = |fmt| one_bits(fmt.fraction.to_u64())

	## Signed zeros, infinities, quiet, negative, signalling and payload
	## NaNs, the subnormal and normal edges, one, the largest finite values
	## and the first power of two where consecutive integers stop existing.
	boundary : Format, U64 -> U64
	boundary = |fmt, index| {
		sign = sign_bit(fmt)
		inf = exponent_mask(fmt)
		quiet = inf.bitwise_or((1.U64).shl_wrap(fmt.fraction - 1))
		bias = one_bits(fmt.exponent.to_u64() - 1)
		one = bias.shl_wrap(fmt.fraction)
		highest = inf.minus_wrap(1)
		table = [
			0,
			sign,
			inf,
			sign.bitwise_or(inf),
			quiet,
			sign.bitwise_or(quiet),
			inf.bitwise_or(1),
			quiet.bitwise_or(0x2a),
			1,
			fraction_mask(fmt),
			fraction_mask(fmt) + 1,
			one,
			sign.bitwise_or(one),
			highest,
			sign.bitwise_or(highest),
			(bias + fmt.fraction.to_u64() + 1).shl_wrap(fmt.fraction),
			sign.bitwise_or(1),
		]
		table.get(index % table.len()) ?? 0
	}

	## A boundary, arbitrary bits, a small integer, or a negated boundary.
	bits_of : Format, Piece -> U64
	bits_of = |fmt, { kind, raw }| {
		all = sign_bit(fmt).shl_wrap(1).minus_wrap(1)
		match kind {
			0 => boundary(fmt, raw)
			1 => raw.bitwise_and(all)
			2 => {
				# Small integers k * 2^0: build k exactly from its bit length.
				k = raw % 1024
				if k == 0 {
					0
				} else {
					length = 64 - k.count_leading_zero_bits().to_u64()
					bias = one_bits(fmt.exponent.to_u64() - 1)
					exponent = (bias + length - 1).shl_wrap(fmt.fraction)
					fraction = k.minus_wrap((1.U64).shl_wrap((length - 1).to_u8_wrap())).shl_wrap((fmt.fraction.to_u64() + 1 - length).to_u8_wrap())
					exponent.bitwise_or(fraction)
				}
			}
			_ => boundary(fmt, raw).bitwise_xor(sign_bit(fmt))
		}
	}

	## Tie the second operand to the first: equal, the other zero or another
	## NaN payload, the opposite sign, or a few units in the last place away.
	related : Format, Piece, Piece, U8, U8 -> (U64, U64)
	related = |fmt, a, b, relation, ulps| {
		x = bits_of(fmt, a)
		free = bits_of(fmt, b)
		step = ulps.to_u64() + 1
		all = sign_bit(fmt).shl_wrap(1).minus_wrap(1)
		y = match relation {
			0 => free
			1 => x
			2 => x.bitwise_xor(sign_bit(fmt))
			3 => x.plus_wrap(step).bitwise_and(all)
			4 => x.minus_wrap(step).bitwise_and(all)
			# Another payload of the same NaN, or the other zero.
			_ => if (class(fmt, x) == Zero) x.bitwise_xor(sign_bit(fmt)) else x.bitwise_xor(1)
		}
		(x, y)
	}

	Class : [Nan, Infinite, Zero, Subnormal, Normal]

	class : Format, U64 -> Class
	class = |fmt, bits| {
		e = bits.bitwise_and(exponent_mask(fmt))
		f = bits.bitwise_and(fraction_mask(fmt))
		if e == exponent_mask(fmt) {
			if (f == 0) Infinite else Nan
		} else if e == 0 {
			if (f == 0) Zero else Subnormal
		} else {
			Normal
		}
	}

	negative : Format, U64 -> Bool
	negative = |fmt, bits| bits.bitwise_and(sign_bit(fmt)) != 0

	## A key that orders non-NaN values numerically: the magnitude bits order
	## like integers, and both zeros map to zero.
	key : Format, U64 -> I128
	key = |fmt, bits| {
		magnitude = bits.bitwise_and(sign_bit(fmt).minus_wrap(1)).to_i128()
		if (negative(fmt, bits)) 0 - magnitude else magnitude
	}

	Order : [Before, Same, After, Unordered]

	order : Format, U64, U64 -> Order
	order = |fmt, a, b|
		if class(fmt, a) == Nan or class(fmt, b) == Nan {
			Unordered
		} else if key(fmt, a) < key(fmt, b) {
			Before
		} else if key(fmt, a) > key(fmt, b) {
			After
		} else {
			Same
		}

	## Results of the builtins on the two operands. `max` and `min` hold the
	## result bits from `to_bits`, widened.
	Observed : {
		is_nan : Bool,
		is_infinite : Bool,
		is_finite : Bool,
		is_zero : Bool,
		is_negative : Bool,
		is_positive : Bool,
		is_float_eq : Bool,
		is_eq : Bool,
		is_gt : Bool,
		is_gte : Bool,
		is_lt : Bool,
		is_lte : Bool,
		max : U64,
		min : U64,
	}

	Hashes : [Equal, Different, Mixed]

	Failure : [Correct, WrongNan, WrongInfinite, WrongFinite, WrongZero, WrongNegative, WrongPositive, WrongFloatEq, WrongEq, WrongGt, WrongGte, WrongLt, WrongLte, WrongMax, WrongMin, WrongHash, Allocated]

	## The value a builtin returned stands for `expected` when both are NaN,
	## or when the bits agree exactly (so -0 and +0 differ).
	stands_for : Format, U64, U64 -> Bool
	stands_for = |fmt, actual, expected|
		if class(fmt, expected) == Nan {
			class(fmt, actual) == Nan
		} else {
			actual == expected
		}

	## `max` and `min` are defined in Builtin.roc with the strict comparisons
	## first, the NaN branches second and a bitwise AND/OR on ties, so they are
	## order-independent: a lone NaN operand yields the other operand, and a
	## tie (only signed zeros differ in bits) keeps +0 for `max` and -0 for
	## `min`.
	##
	## `is_eq` is the IEEE `==` used by `Dict` and `Set` keys: 0.0 and -0.0
	## are one key, and NaN equals nothing.
	##
	## Floats hash equally when both are NaN, both are zero, or their bits
	## match (Hasher.write_f32 and write_f64 collapse zeros and NaNs).
	## The bits `max` returns under that law.
	expected_max : Format, U64, U64 -> U64
	expected_max = |fmt, a, b|
		if class(fmt, a) == Nan {
			b
		} else if class(fmt, b) == Nan {
			a
		} else if order(fmt, a, b) == After {
			a
		} else if order(fmt, a, b) == Before {
			b
		} else {
			a.bitwise_and(b)
		}

	## The bits `min` returns under that law.
	expected_min : Format, U64, U64 -> U64
	expected_min = |fmt, a, b|
		if class(fmt, a) == Nan {
			b
		} else if class(fmt, b) == Nan {
			a
		} else if order(fmt, a, b) == Before {
			a
		} else if order(fmt, a, b) == After {
			b
		} else {
			a.bitwise_or(b)
		}

	judge : Format, U64, U64, Observed, Hashes, U64 -> Failure
	judge = |fmt, a, b, o, hashes, allocations| {
		c = class(fmt, a)
		ab = order(fmt, a, b)
		same_hash_class = (c == Nan and class(fmt, b) == Nan) or (c == Zero and class(fmt, b) == Zero) or a == b
		if allocations != 0 {
			Allocated
		} else if o.is_nan != (c == Nan) {
			WrongNan
		} else if o.is_infinite != (c == Infinite) {
			WrongInfinite
		} else if o.is_finite != (c != Nan and c != Infinite) {
			WrongFinite
		} else if o.is_zero != (c == Zero) {
			WrongZero
		} else if o.is_negative != (c != Nan and c != Zero and negative(fmt, a)) {
			WrongNegative
		} else if o.is_positive != (c != Nan and c != Zero and !negative(fmt, a)) {
			WrongPositive
		} else if o.is_float_eq != (ab == Same) {
			WrongFloatEq
		} else if o.is_eq != (ab == Same) {
			WrongEq
		} else if o.is_gt != (ab == After) {
			WrongGt
		} else if o.is_gte != (ab == After or ab == Same) {
			WrongGte
		} else if o.is_lt != (ab == Before) {
			WrongLt
		} else if o.is_lte != (ab == Before or ab == Same) {
			WrongLte
		} else if !stands_for(fmt, o.max, expected_max(fmt, a, b)) {
			WrongMax
		} else if !stands_for(fmt, o.min, expected_min(fmt, a, b)) {
			WrongMin
		} else if hashes != (if (same_hash_class) Equal else Different) {
			WrongHash
		} else {
			Correct
		}
	}

	mutant! : Str, Format, U64, U64, Observed, Hashes, Failure => {}
	mutant! = |goal, fmt, a, b, faulty, hashes, failure| {
		if judge(fmt, a, b, faulty, hashes, 0) != failure {
			crash "${goal} went undetected for bits ${a.to_str()}, ${b.to_str()}"
		}
		Star.mark!(goal)
	}

	## Check a passing observation, then witness realistic faults on the
	## named examples' inputs.
	verify! : Format, U64, U64, Observed, Hashes, U64 => {}
	verify! = |fmt, a, b, o, hashes, allocations| {
		failure = judge(fmt, a, b, o, hashes, allocations)
		if failure != Correct {
			crash "float comparison ${Str.inspect(failure)} for bits ${a.to_str()}, ${b.to_str()}: ${Str.inspect(o)}, hashes ${Str.inspect(hashes)}"
		}
		zero = 0
		minus_zero = sign_bit(fmt)
		one = boundary(fmt, 11)
		quiet = boundary(fmt, 4)
		if a == zero and b == minus_zero {
			Star.mark!("signed zeros")
			mutant!("mutant:float-eq-by-bits", fmt, a, b, { ..o, is_float_eq: Bool.False }, hashes, WrongFloatEq)
			mutant!("mutant:eq-by-bits", fmt, a, b, { ..o, is_eq: Bool.False }, hashes, WrongEq)
			mutant!("mutant:max-returns-second-on-tie", fmt, a, b, { ..o, max: b }, hashes, WrongMax)
			mutant!("mutant:hash-sign-of-zero", fmt, a, b, o, Different, WrongHash)
			mutant!("mutant:gt-by-signed-bits", fmt, a, b, { ..o, is_gt: Bool.True }, hashes, WrongGt)
		}
		if a == minus_zero and b == zero {
			Star.mark!("negative zero")
			mutant!("mutant:negative-by-sign-bit", fmt, a, b, { ..o, is_negative: Bool.True }, hashes, WrongNegative)
			mutant!("mutant:zero-by-bits", fmt, a, b, { ..o, is_zero: Bool.False }, hashes, WrongZero)
			mutant!("mutant:min-returns-second-on-tie", fmt, a, b, { ..o, min: b }, hashes, WrongMin)
		}
		if class(fmt, a) == Nan and b == one {
			Star.mark!("NaN first")
			mutant!("mutant:nan-equals-anything", fmt, a, b, { ..o, is_gte: Bool.True }, hashes, WrongGte)
			mutant!("mutant:max-propagates-first-nan", fmt, a, b, { ..o, max: quiet }, hashes, WrongMax)
			mutant!("mutant:nan-is-finite", fmt, a, b, { ..o, is_finite: Bool.True }, hashes, WrongFinite)
			mutant!("mutant:nan-is-positive", fmt, a, b, { ..o, is_positive: Bool.True }, hashes, WrongPositive)
		}
		if a == one and class(fmt, b) == Nan {
			Star.mark!("NaN second")
			mutant!("mutant:max-propagates-second-nan", fmt, a, b, { ..o, max: quiet }, hashes, WrongMax)
			mutant!("mutant:min-propagates-second-nan", fmt, a, b, { ..o, min: quiet }, hashes, WrongMin)
			mutant!("mutant:nan-lte", fmt, a, b, { ..o, is_lte: Bool.True }, hashes, WrongLte)
		}
		# A signalling NaN against a quiet one.
		if a == exponent_mask(fmt).bitwise_or(1) and b == quiet {
			Star.mark!("NaN payloads")
			mutant!("mutant:hash-nan-payload", fmt, a, b, o, Different, WrongHash)
			mutant!("mutant:nan-reflexive", fmt, a, b, { ..o, is_eq: Bool.True }, hashes, WrongEq)
			mutant!("mutant:nan-check-quiet-bit", fmt, a, b, { ..o, is_nan: class(fmt, a) == Nan and a.bitwise_and((1.U64).shl_wrap(fmt.fraction - 1)) != 0 }, hashes, WrongNan)
		}
		if a == exponent_mask(fmt) and b == exponent_mask(fmt) - 1 {
			Star.mark!("infinity above highest")
			mutant!("mutant:infinite-is-finite", fmt, a, b, { ..o, is_finite: Bool.True }, hashes, WrongFinite)
			mutant!("mutant:lt-signed-mantissa", fmt, a, b, { ..o, is_lt: Bool.True }, hashes, WrongLt)
		}
		if a == sign_bit(fmt).bitwise_or(exponent_mask(fmt)) {
			Star.mark!("negative infinity")
			mutant!("mutant:infinite-checks-positive-only", fmt, a, b, { ..o, is_infinite: Bool.False }, hashes, WrongInfinite)
		}
		if a == 1 and b == zero {
			Star.mark!("least subnormal")
			mutant!("mutant:subnormal-flushed", fmt, a, b, { ..o, is_zero: Bool.True }, hashes, WrongZero)
			mutant!("mutant:hash-flushes-subnormal", fmt, a, b, o, Equal, WrongHash)
		}
		if judge(fmt, a, b, o, hashes, 1) != Allocated {
			crash "a heap allocation went undetected"
		}
		Star.mark!("mutant:allocates")
	}

	## Does `bits` round a constant correctly? `digits` holds the constant's
	## first 37 significant decimal digits, so the constant c lies in
	## [digits, digits + 1) / 10^36. The value m * 2^-s rounds c to nearest
	## exactly when |m * 2^-s - c| <= 2^-s / 2. Scaled by 2^(s+1) * 10^36 and
	## with the digits' own error bounded by 2^(s+1), it suffices that
	## |2 m 10^36 - 2^(s+1) digits| + 2^(s+1) < 10^36. The constants must be
	## normal with value in [1, 8).
	rounds_constant : Format, U64, U128 -> Bool
	rounds_constant = |fmt, bits, digits| {
		bias = one_bits(fmt.exponent.to_u64() - 1)
		e = bits.bitwise_and(exponent_mask(fmt)).shr_zf_wrap(fmt.fraction)
		if class(fmt, bits) != Normal or negative(fmt, bits) or e < bias or e > bias + 2 {
			Bool.False
		} else {
			m = bits.bitwise_and(fraction_mask(fmt)).bitwise_or(fraction_mask(fmt) + 1).to_u128()
			s = (fmt.fraction.to_u64() - (e - bias)).to_u8_wrap()
			scale = 1_000_000_000_000_000_000_000_000_000_000_000_000.U128
			scaled = Limb.mul(2 * m, scale)
			anchored = Limb.shl(Limb.from(digits), s + 1)
			difference = if (Limb.lte(anchored, scaled)) Limb.sub(scaled, anchored) else Limb.sub(anchored, scaled)
			slack = Limb.add(difference, Limb.shl(Limb.from(1), s + 1))
			Limb.lte(slack, Limb.from(scale)) and slack != Limb.from(scale)
		}
	}

	pi_digits : U128
	pi_digits = 3_141_592_653_589_793_238_462_643_383_279_502_884

	e_digits : U128
	e_digits = 2_718_281_828_459_045_235_360_287_471_352_662_497

	tau_digits : U128
	tau_digits = 6_283_185_307_179_586_476_925_286_766_559_005_768

	## The constants in a fixed order: default, highest, lowest, nan,
	## infinity, e, pi, tau. Bits come from `to_bits`.
	wrong_constants : Format, List(U64) -> List(Str)
	wrong_constants = |fmt, bits| {
		at = |i| bits.get(i) ?? 0
		highest = exponent_mask(fmt) - 1
		checks = [
			("default", at(0) == 0),
			("highest", at(1) == highest),
			("lowest", at(2) == highest.bitwise_or(sign_bit(fmt))),
			("nan", class(fmt, at(3)) == Nan),
			("infinity", at(4) == exponent_mask(fmt)),
			("e", rounds_constant(fmt, at(5), e_digits)),
			("pi", rounds_constant(fmt, at(6), pi_digits)),
			("tau", rounds_constant(fmt, at(7), tau_digits)),
		]
		checks.keep_if(|(_, ok)| !ok).map(|(name, _)| name)
	}

	## Constant checks plus witnesses that truncating instead of rounding
	## (one unit lower in the last place where the rounding went up) or a
	## neighbouring value is rejected. `nudge` comes from the input, so the
	## witnesses run on the constants example.
	verify_constants! : Format, List(U64), U64 => {}
	verify_constants! = |fmt, bits, nudge| {
		for name in wrong_constants(fmt, bits) {
			crash "constant ${name} is wrong"
		}
		Star.mark!("constants")
		if nudge != 0 {
			for (index, name) in [(5, "e"), (6, "pi"), (7, "tau")] {
				above = bits.set(index, (bits.get(index) ?? 0) + nudge) ?? []
				below = bits.set(index, (bits.get(index) ?? 0) - nudge) ?? []
				if wrong_constants(fmt, above) != [name] or wrong_constants(fmt, below) != [name] {
					crash "a neighbour of ${name} went undetected"
				}
			}
			Star.mark!("mutant:constant-off-by-one-ulp")
			highest_up = bits.set(1, (bits.get(1) ?? 0) + nudge) ?? []
			if wrong_constants(fmt, highest_up) != ["highest"] {
				crash "infinity as highest went undetected"
			}
			Star.mark!("mutant:highest-is-infinity")
		}
	}

	goals : List(Str)
	goals = [
		"compare",
		"to_hash",
		"constants",
		"signed zeros",
		"negative zero",
		"NaN first",
		"NaN second",
		"NaN payloads",
		"infinity above highest",
		"negative infinity",
		"least subnormal",
		"mutant:constant-off-by-one-ulp",
		"mutant:highest-is-infinity",
		"mutant:float-eq-by-bits",
		"mutant:eq-by-bits",
		"mutant:max-returns-second-on-tie",
		"mutant:hash-sign-of-zero",
		"mutant:gt-by-signed-bits",
		"mutant:negative-by-sign-bit",
		"mutant:zero-by-bits",
		"mutant:min-returns-second-on-tie",
		"mutant:nan-equals-anything",
		"mutant:max-propagates-first-nan",
		"mutant:nan-is-finite",
		"mutant:nan-is-positive",
		"mutant:max-propagates-second-nan",
		"mutant:min-propagates-second-nan",
		"mutant:nan-lte",
		"mutant:hash-nan-payload",
		"mutant:nan-reflexive",
		"mutant:nan-check-quiet-bit",
		"mutant:infinite-is-finite",
		"mutant:lt-signed-mantissa",
		"mutant:infinite-checks-positive-only",
		"mutant:subnormal-flushed",
		"mutant:hash-flushes-subnormal",
		"mutant:allocates",
	]
}
