app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Fuzz
import pf.Star
import Digits
import Exact
import Wide

## Numeric literals. `Numeral` is opaque and the compiler builds one only
## for a literal in the source, at compile time, so no generator can make
## one: this target is a table of literals, and the generator picks rows.
## Each literal goes to `Lit.from_numeral`, which records the accessors
## `is_negative`, `digits_before_pt` (base 256, most significant first, no
## leading zero, `[]` for zero), `digits_after_pt` and
## `digits_after_pt_count`, and every builtin `from_numeral`. The reference
## is each row's plain decimal digits: their base-256 value is computed
## with arbitrary-precision integers, an integer type takes a literal with
## no fraction exactly when it is in range, `Dec` exactly when it is
## representable, and a float rounds to nearest, keeps the sign, and fails
## only on overflow. Every call happens during compile-time evaluation,
## so there is no runtime operation to measure for allocations.
Lit := {
	neg : Bool,
	before : List(U8),
	after : List(U8),
	count : U64,
	u8 : Try(U8, [InvalidNumeral(Str)]),
	i8 : Try(I8, [InvalidNumeral(Str)]),
	u16 : Try(U16, [InvalidNumeral(Str)]),
	i16 : Try(I16, [InvalidNumeral(Str)]),
	u32 : Try(U32, [InvalidNumeral(Str)]),
	i32 : Try(I32, [InvalidNumeral(Str)]),
	u64 : Try(U64, [InvalidNumeral(Str)]),
	i64 : Try(I64, [InvalidNumeral(Str)]),
	u128 : Try(U128, [InvalidNumeral(Str)]),
	i128 : Try(I128, [InvalidNumeral(Str)]),
	dec : Try(Dec, [InvalidNumeral(Str)]),
	f32 : Try(F32, [InvalidNumeral(Str)]),
	f64 : Try(F64, [InvalidNumeral(Str)]),
}.{
	from_numeral : Numeral -> Try(Lit, [InvalidNumeral(Str)])
	from_numeral = |n| Ok(
		Lit.{
			neg: n.is_negative(),
			before: n.digits_before_pt(),
			after: n.digits_after_pt(),
			count: n.digits_after_pt_count(),
			u8: U8.from_numeral(n),
			i8: I8.from_numeral(n),
			u16: U16.from_numeral(n),
			i16: I16.from_numeral(n),
			u32: U32.from_numeral(n),
			i32: I32.from_numeral(n),
			u64: U64.from_numeral(n),
			i64: I64.from_numeral(n),
			u128: U128.from_numeral(n),
			i128: I128.from_numeral(n),
			dec: Dec.from_numeral(n),
			f32: F32.from_numeral(n),
			f64: F64.from_numeral(n),
		},
	)
}

## A row: the literal and the decimal digits it stands for.
Row : { name : Str, lit : Lit, neg : Bool, whole : Str, fraction : Str }

Phantom(a) := [Marker]

SealedTagNum(a) := { before : List(U8), neg : Bool }.{
	from_numeral : Numeral -> Try(SealedTagNum(a), [InvalidNumeral(Str)])
	from_numeral = |n| Ok(SealedTagNum.{ before: n.digits_before_pt(), neg: n.is_negative() })
}

sealed_numeral : {} -> { lit : Lit, marker : Phantom(a) }
sealed_numeral = |_| { lit: 256, marker: Marker }

sealed_numeral_const : { lit : Lit, marker : Phantom(a) }
sealed_numeral_const = { lit: -128, marker: Marker }

sealed_custom_numeral : {} -> SealedTagNum(a)
sealed_custom_numeral = |_| -356

poly_num_src = { lit: 356.5170, tag: TagA }

poly_num_lit = poly_num_src.lit

guarded_numeral : U64 -> Lit
guarded_numeral = |z| if (z != 0) crash "convNumeral: nonzero guard" else 1.5e-2

rt_num : U8, a -> a
rt_num = |idx, v| if (idx == 255) v else v

lit_eq : Lit, Lit -> Bool
lit_eq = |a, b|
	a.neg == b.neg
		and a.before == b.before
		and a.after == b.after
		and a.count == b.count
		and a.u8 == b.u8
		and a.i64 == b.i64
		and a.u128 == b.u128
		and a.i128 == b.i128
		and a.dec == b.dec

zeros : U64 -> Str
zeros = |n| Str.from_utf8(List.repeat('0', n)) ?? ""

rows : List(Row)
rows = [
	{ name: "0", lit: 0, neg: Bool.False, whole: "0", fraction: "" },
	{ name: "255", lit: 255, neg: Bool.False, whole: "255", fraction: "" },
	{ name: "256", lit: 256, neg: Bool.False, whole: "256", fraction: "" },
	{ name: "356.5170", lit: 356.5170, neg: Bool.False, whole: "356", fraction: "5170" },
	{ name: "1.0", lit: 1.0, neg: Bool.False, whole: "1", fraction: "0" },
	{ name: "0.25", lit: 0.25, neg: Bool.False, whole: "0", fraction: "25" },
	{ name: "1_000", lit: 1_000, neg: Bool.False, whole: "1000", fraction: "" },
	{ name: "0xff", lit: 0xff, neg: Bool.False, whole: "255", fraction: "" },
	{ name: "1e3", lit: 1e3, neg: Bool.False, whole: "1000", fraction: "" },
	{ name: "1.5e-2", lit: 1.5e-2, neg: Bool.False, whole: "0", fraction: "015" },
	{ name: "-128", lit: -128, neg: Bool.True, whole: "128", fraction: "" },
	{ name: "-129", lit: -129, neg: Bool.True, whole: "129", fraction: "" },
	{ name: "127", lit: 127, neg: Bool.False, whole: "127", fraction: "" },
	{ name: "65535", lit: 65535, neg: Bool.False, whole: "65535", fraction: "" },
	{ name: "65536", lit: 65536, neg: Bool.False, whole: "65536", fraction: "" },
	{ name: "-32769", lit: -32769, neg: Bool.True, whole: "32769", fraction: "" },
	{ name: "-2147483648", lit: -2147483648, neg: Bool.True, whole: "2147483648", fraction: "" },
	{ name: "4294967296", lit: 4294967296, neg: Bool.False, whole: "4294967296", fraction: "" },
	{ name: "9223372036854775807", lit: 9223372036854775807, neg: Bool.False, whole: "9223372036854775807", fraction: "" },
	{ name: "-9223372036854775808", lit: -9223372036854775808, neg: Bool.True, whole: "9223372036854775808", fraction: "" },
	{ name: "18446744073709551616", lit: 18446744073709551616, neg: Bool.False, whole: "18446744073709551616", fraction: "" },
	{ name: "U128 maximum", lit: 340282366920938463463374607431768211455, neg: Bool.False, whole: "340282366920938463463374607431768211455", fraction: "" },
	{ name: "2^128", lit: 340282366920938463463374607431768211456, neg: Bool.False, whole: "340282366920938463463374607431768211456", fraction: "" },
	{ name: "I128 minimum", lit: -170141183460469231731687303715884105728, neg: Bool.True, whole: "170141183460469231731687303715884105728", fraction: "" },
	{ name: "Dec highest", lit: 170141183460469231731.687303715884105727, neg: Bool.False, whole: "170141183460469231731", fraction: "687303715884105727" },
	{ name: "Dec lowest", lit: -170141183460469231731.687303715884105728, neg: Bool.True, whole: "170141183460469231731", fraction: "687303715884105728" },
	{ name: "past Dec highest", lit: 170141183460469231731.687303715884105728, neg: Bool.False, whole: "170141183460469231731", fraction: "687303715884105728" },
	{ name: "one atto", lit: 0.000000000000000001, neg: Bool.False, whole: "0", fraction: "000000000000000001" },
	{ name: "a tenth of an atto", lit: 0.0000000000000000001, neg: Bool.False, whole: "0", fraction: "0000000000000000001" },
	{ name: "-0.0", lit: -0.0, neg: Bool.True, whole: "0", fraction: "0" },
	{ name: "-1.5", lit: -1.5, neg: Bool.True, whole: "1", fraction: "5" },
	{ name: "0.1", lit: 0.1, neg: Bool.False, whole: "0", fraction: "1" },
	{ name: "2^53 + 1", lit: 9007199254740993, neg: Bool.False, whole: "9007199254740993", fraction: "" },
	{ name: "F32 overflow threshold", lit: 340282356779733661637539395458142568448, neg: Bool.False, whole: "340282356779733661637539395458142568448", fraction: "" },
	{ name: "below the F32 overflow threshold", lit: 340282356779733661637539395458142568447, neg: Bool.False, whole: "340282356779733661637539395458142568447", fraction: "" },
	{ name: "1e309", lit: 1e309, neg: Bool.False, whole: "1${zeros(309)}", fraction: "" },
	{ name: "-1e-400", lit: -1e-400, neg: Bool.True, whole: "0", fraction: "${zeros(399)}1" },
	{ name: "3e-324", lit: 3e-324, neg: Bool.False, whole: "0", fraction: "${zeros(323)}3" },
	{ name: "long fraction", lit: 123456789012345678901234567890.123456789, neg: Bool.False, whole: "123456789012345678901234567890", fraction: "123456789" },
]

digits_of : Str -> List(U8)
digits_of = |s| s.to_utf8().map(|c| c - '0')

## The base-256 digits of a decimal digit list, without leading zeros.
base256 : List(U8) -> List(U8)
base256 = |ds| {
	var $value = []
	for d in ds {
		$value = Exact.plus_small(Exact.times($value, 10), d.to_u64())
	}
	# Little-endian 32-bit limbs to big-endian bytes.
	var $bytes = []
	for limb in Exact.trim($value) {
		for i in (0.U8).until(4) {
			$bytes = $bytes.append(limb.shr_zf_wrap(8 * i).bitwise_and(0xFF).to_u8_wrap())
		}
	}
	var $out = $bytes.rev()
	while $out.first() == Ok(0) {
		$out = $out.drop_first(1)
	}
	$out
}

kill! : Str, a, a, a => {} where [a.is_eq : a, a -> Bool]
kill! = |goal, want, got, mutated| {
	if mutated != want {
		if mutated == got {
			crash "${goal} went undetected"
		}
		Star.mark!(goal)
	}
}

ints : Lit -> List((Wide.Type, Try(Wide.Value, [InvalidNumeral(Str)])))
ints = |l| [
	(Wide.u8, l.u8.map_ok(Wide.of_u8)),
	(Wide.i8, l.i8.map_ok(Wide.of_i8)),
	(Wide.u16, l.u16.map_ok(Wide.of_u16)),
	(Wide.i16, l.i16.map_ok(Wide.of_i16)),
	(Wide.u32, l.u32.map_ok(Wide.of_u32)),
	(Wide.i32, l.i32.map_ok(Wide.of_i32)),
	(Wide.u64, l.u64.map_ok(Wide.of_u64)),
	(Wide.i64, l.i64.map_ok(Wide.of_i64)),
	(Wide.u128, l.u128.map_ok(Wide.of_u128)),
	(Wide.i128, l.i128.map_ok(Wide.of_i128)),
]

test! : U8 => Fuzz.Outcome
test! = |index| {
	row = rows.get(index.to_u64()) ?? return Fuzz.reject
	l = row.lit
	whole = digits_of(row.whole)
	fraction = digits_of(row.fraction)
	x = Digits.decimal(whole, fraction) ?? crash "row ${row.name} has no value"

	# The accessors.
	if l.neg != row.neg {
		crash "${row.name}: is_negative returned ${Str.inspect(l.neg)}"
	}
	want_before = base256(whole)
	want_after = base256(fraction)
	if l.before != want_before {
		crash "${row.name}: digits_before_pt returned ${Str.inspect(l.before)}, expected ${Str.inspect(want_before)}"
	}
	if l.after != want_after or l.count != fraction.len() {
		crash "${row.name}: digits after the point were ${Str.inspect((l.after, l.count))}, expected ${Str.inspect((want_after, fraction.len()))}"
	}
	if want_before.len() >= 2 {
		Star.mark!("several base-256 digits")
		kill!("mutant:base-256 digits reversed", want_before, l.before, want_before.rev())
	}
	if want_before.is_empty() {
		Star.mark!("zero before the point")
		kill!("mutant:zero as a digit", want_before, l.before, [0])
	}
	if fraction.len() != want_after.len() {
		Star.mark!("fraction count differs from its bytes")
		kill!("mutant:count of base-256 digits", fraction.len(), l.count, want_after.len())
	}
	if fraction.first() == Ok(0) {
		Star.mark!("leading fraction zero")
	}

	# The integer types.
	whole_number = Digits.whole_value(x)
	fraction_is_zero = fraction.all(|d| d == 0)
	for (t, got) in ints(l) {
		if fraction.is_empty() or !fraction_is_zero {
			want = match whole_number {
				Ok(v) if fraction.is_empty() => {
					value = Wide.value(row.neg, v)
					if (Wide.fits(value, t)) Ok(value) else Err(OutOfRange)
				}
				_ => Err(OutOfRange)
			}
			observed = got.map_err(|_| OutOfRange)
			if observed != want {
				crash "${t.name}.from_numeral(${row.name}) returned ${Str.inspect(got)}, expected ${Str.inspect(want)}"
			}
			Star.mark!(if (want == Err(OutOfRange)) "integer rejected" else "integer accepted")
			match want {
				Ok(v) if v == Wide.max(t) or v == Wide.min(t) => {
					Star.mark!("integer at its limit")
					kill!("mutant:limit rejected", want, observed, Err(OutOfRange))
				}
				Err(_) => match whole_number {
					Ok(v) if fraction.is_empty() => kill!("mutant:literal wraps", want, observed, Ok(Wide.wrap(Wide.value(row.neg, v), t)))
					_ => {}
				}
				_ => {}
			}
			if row.neg and !t.signed and want == Err(OutOfRange) {
				kill!("mutant:sign ignored", want, observed, whole_number.map_ok(|v| Wide.value(Bool.False, v)).map_err(|_| OutOfRange))
			}
		}
	}

	# Dec, exact.
	magnitude = Digits.attos_limit(x, row.neg)
	want_dec = magnitude.map_ok(|a| Dec.from_attos(Wide.to_i128(Wide.value(row.neg, a))))
	got_dec = l.dec.map_err(|_| OutOfRange)
	if got_dec != want_dec {
		crash "Dec.from_numeral(${row.name}) returned ${Str.inspect(l.dec)}, expected ${Str.inspect(want_dec)}"
	}
	Star.mark!(if (want_dec == Err(OutOfRange)) "Dec rejected" else "Dec accepted")

	# Floats: the magnitude rounds correctly and the sign is kept.
	floats = [
		(Exact.f32, l.f32.map_ok(|f| f.to_bits().to_u64()).map_err(|_| OutOfRange)),
		(Exact.f64, l.f64.map_ok(|f| f.to_bits()).map_err(|_| OutOfRange)),
	]
	for (fmt, got) in floats {
		sign = Exact.sign_bit(Bool.True, fmt)
		magnitude_bits = got.map_ok(|b| b.bitwise_and(sign.bitwise_not()))
		verdict = Digits.judge_float(Ok(x), magnitude_bits, fmt)
		if verdict != Correct {
			crash "${fmt.name}.from_numeral(${row.name}) returned ${Str.inspect(got)}: ${Str.inspect(verdict)}"
		}
		match got {
			Ok(b) => {
				if (b.bitwise_and(sign) != 0) != row.neg {
					crash "${fmt.name}.from_numeral(${row.name}) lost the sign"
				}
				if row.neg {
					Star.mark!("${fmt.name} negative")
					if Digits.judge_float(Ok(x), Ok(b), fmt) == Correct {
						crash "mutant:float sign ignored went undetected"
					}
					Star.mark!("mutant:float sign ignored")
				}
				if magnitude_bits == Ok(0) and !Digits.is_zero(x) {
					Star.mark!("${fmt.name} underflow")
				}
			}
			Err(_) => {
				Star.mark!("${fmt.name} overflow")
				if Digits.judge_float(Ok(x), Ok(Exact.infinity(Bool.False, fmt)), fmt) == Correct {
					crash "mutant:overflow is infinity went undetected"
				}
				Star.mark!("mutant:overflow is infinity")
			}
		}
	}
	if index == 0 {
		z = if (index == 255) 1.U64 else 0.U64
		s_dyn = sealed_numeral({})
		s_con = rt_num(index, sealed_numeral_const)
		s_cus = rt_num(index, sealed_custom_numeral({}))
		row_256 = (rows.get(2) ?? row).lit
		row_neg128 = (rows.get(10) ?? row).lit
		row_356 = (rows.get(3) ?? row).lit
		row_15e_2 = (rows.get(9) ?? row).lit
		if !lit_eq(s_dyn.lit, row_256) or !lit_eq(s_con.lit, row_neg128) or s_cus.before != [1, 100] or !s_cus.neg {
			crash "sealed polymorphic numeral literal mismatch"
		}
		if !lit_eq(rt_num(index, poly_num_lit), row_356) {
			crash "chained polymorphic numeral constant mismatch"
		}
		Star.mark!("sealed polymorphic numeral literal")
		if !lit_eq(guarded_numeral(z), row_15e_2) {
			crash "guarded hoisted numeral literal mismatch"
		}
		Star.mark!("guarded hoisted numeral literal")
	}
	Fuzz.keep
}

target = Fuzz.target_with!({
	name: "convNumeral",
	generator: Fuzz.u8_in(0, 38),
	examples: rows.map_with_index(|row, i| Fuzz.example({ name: row.name, revision: "1", make: || i.to_u8_wrap() })),
	test!,
	show: |i| rows.get(i.to_u64()).map_ok(|r| r.name) ?? "no row",
}).with_goals([
	"several base-256 digits",
	"zero before the point",
	"fraction count differs from its bytes",
	"leading fraction zero",
	"integer rejected",
	"integer accepted",
	"integer at its limit",
	"Dec rejected",
	"Dec accepted",
	"F32 negative",
	"F64 negative",
	"F32 underflow",
	"F64 underflow",
	"F32 overflow",
	"F64 overflow",
	"sealed polymorphic numeral literal",
	"guarded hoisted numeral literal",
	"mutant:base-256 digits reversed",
	"mutant:zero as a digit",
	"mutant:count of base-256 digits",
	"mutant:limit rejected",
	"mutant:literal wraps",
	"mutant:sign ignored",
	"mutant:float sign ignored",
	"mutant:overflow is infinity",
])
