app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Exact
import Digits
import Probe
import Wide

## Building numbers from lists of base-10 digits, most significant first:
## `from_int_digits` on every integer type, `Dec`, `F32` and `F64`, and
## `from_dec_digits((whole, fraction))` on `Dec`, `F32` and `F64`. Every item
## must be `0` to `9`, and `from_int_digits` needs at least one digit;
## `from_dec_digits` needs a digit in either list. An integer or `Dec`
## succeeds exactly when the value is representable; a float rounds to
## nearest, ties to even, and fails only when that rounding overflows. The
## reference keeps the value as an exact `significand * 10^exponent`; floats
## are judged against the result's exact rounding interval. The digit lists
## are borrowed: the call allocates nothing it keeps and never changes them.
##
## The digits are `lead` zeros (up to 400, past the F64 subnormals), the significant digits `sig`, then `trail`
## zeros; `from_dec_digits` splits them `point` digits from the start. When
## `flaw` is 5, the item `flaw_digit` (made at least 10) replaces the digit
## at `point`.
Input : { lead : U16, sig : List(U8), trail : U8, point : U8, flaw : U8, flaw_digit : U8, shape : U8 }

generator : Fuzz.Generator(Input)
generator = {
	lead: Fuzz.u16_in(0, 400),
	sig: Fuzz.list(Fuzz.u8_in(0, 9), 42),
	trail: Fuzz.u8_in(0, 45),
	point: Fuzz.u8,
	flaw: Fuzz.u8_in(0, 5),
	flaw_digit: Fuzz.u8,
	shape: Fuzz.u8_in(0, 2),
}.Fuzz

valid : Input -> Bool
valid = |input| input.lead <= 400 and input.sig.len() <= 42 and input.sig.all(|d| d <= 9) and input.trail <= 45 and input.flaw <= 5 and input.shape <= 2

digits : Input -> List(U8)
digits = |input| {
	all = List.repeat(0, input.lead.to_u64()).concat(input.sig).concat(List.repeat(0, input.trail.to_u64()))
	if input.flaw == 5 and !all.is_empty() {
		at = input.point.to_u64() % all.len()
		bad = if (input.flaw_digit < 10) 10 + input.flaw_digit else input.flaw_digit
		all.take_first(at).append(bad).concat(all.drop_first(at + 1))
	} else {
		all
	}
}

split : Input, List(U8) -> (List(U8), List(U8))
split = |input, all| {
	cut = input.point.to_u64() % (all.len() + 1)
	(all.take_first(cut), all.drop_first(cut))
}

## The next float toward zero.
toward_zero : U64 -> U64
toward_zero = |bits| if (bits == 0) 0 else bits - 1

kill_float! : Str, Try(Digits.Decimal, [Invalid, Empty]), Exact.Fmt, Try(U64, [OutOfRange]), Try(U64, [OutOfRange]) => {}
kill_float! = |goal, want, fmt, got, mutated| {
	if mutated != got {
		if Digits.judge_float(want, mutated, fmt) == Correct {
			crash "${goal} went undetected for ${fmt.name}"
		}
		Star.mark!(goal)
	}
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

## The list in a storage shape: 0 unique, 1 with spare capacity, 2 a
## seamless slice of a longer list.
shaped : List(U8), U8 -> List(U8)
shaped = |list, shape| match shape {
	0 => list.map(|d| d)
	1 => List.with_capacity(list.len() + 32).concat(list)
	_ => [7, 7, 7].concat(list).append(7).sublist({ start: 3, len: list.len() })
}

## Allocation ceiling for `calls` conversions of `len` digits: each builds
## its text in a buffer that grows by doubling (a few allocations, at most
## four times the digits plus headers), and keeps nothing.
budget : U64, U64 -> Probe.Budget
budget = |calls, len| { calls: 8 * calls, bytes: calls * (4 * len + 512), live: 0 }

ints = |all| {
	u8: U8.from_int_digits(all).map_ok(Wide.of_u8),
	i8: I8.from_int_digits(all).map_ok(Wide.of_i8),
	u16: U16.from_int_digits(all).map_ok(Wide.of_u16),
	i16: I16.from_int_digits(all).map_ok(Wide.of_i16),
	u32: U32.from_int_digits(all).map_ok(Wide.of_u32),
	i32: I32.from_int_digits(all).map_ok(Wide.of_i32),
	u64: U64.from_int_digits(all).map_ok(Wide.of_u64),
	i64: I64.from_int_digits(all).map_ok(Wide.of_i64),
	u128: U128.from_int_digits(all).map_ok(Wide.of_u128),
	i128: I128.from_int_digits(all).map_ok(Wide.of_i128),
}

int_results = |r| [
	(Wide.u8, r.u8),
	(Wide.i8, r.i8),
	(Wide.u16, r.u16),
	(Wide.i16, r.i16),
	(Wide.u32, r.u32),
	(Wide.i32, r.i32),
	(Wide.u64, r.u64),
	(Wide.i64, r.i64),
	(Wide.u128, r.u128),
	(Wide.i128, r.i128),
]

test! : Input => Fuzz.Outcome
test! = |input| {
	if !valid(input) {
		return Fuzz.reject
	}
	all = digits(input)
	(whole, fraction) = split(input, all)
	snapshot = all.map(|d| d)
	list = shaped(all, input.shape)
	pair = (shaped(whole, input.shape), shaped(fraction, input.shape))
	want_int = Digits.decimal(all, [])
	want_dec = Digits.decimal(whole, fraction)

	before = Star.live_alloc_count!()
	{ value: r, stats } = Star.measure!("integer from_int_digits", || ints(list))
	Probe.check!("integer from_int_digits", budget(10, all.len()), stats)
	Probe.baseline!("integer from_int_digits", before)
	for (t, got) in int_results(r) {
		want = match want_int {
			Ok(x) => match Digits.whole_value(x) {
				Ok(v) if Wide.fits(Wide.value(Bool.False, v), t) => Ok(Wide.value(Bool.False, v))
				_ => Err(OutOfRange)
			}
			Err(_) => Err(OutOfRange)
		}
		if got != want {
			crash "${t.name}.from_int_digits(${Str.inspect(snapshot)}) returned ${Str.inspect(got)}, expected ${Str.inspect(want)}"
		}
		Star.mark!(if (want == Err(OutOfRange)) "${t.name} rejected" else "${t.name} built")
		match want_int {
			Ok(x) => {
				if Digits.whole_value(x) == Err(OutOfRange) {
					Star.mark!("past 2^128")
				}
				v = Digits.whole_value(x) ?? U128.highest
				# Wrapping past the type, the classic multiply-and-add overflow.
				if want == Err(OutOfRange) {
					kill!("mutant:overflow wraps", want, got, Ok(Wide.from_pattern(v, t)))
				} else if v == Wide.pattern(Wide.max(t)) {
					Star.mark!("${t.name} maximum")
					kill!("mutant:maximum rejected", want, got, Err(OutOfRange))
				}
				# Rejecting more digits than the type's maximum has, though they
				# are leading zeros.
				if want != Err(OutOfRange) and all.len() > Wide.text(Wide.max(t)).len() {
					Star.mark!("leading zeros past the width")
					kill!("mutant:digit count limited", want, got, Err(OutOfRange))
				}
			}
			Err(Invalid) => {
				Star.mark!("invalid digit")
				# An item taken mod 10, or as its own value.
				kill!("mutant:invalid digit accepted", want, got, Ok(Wide.zero))
			}
			Err(Empty) => {
				Star.mark!("empty")
				kill!("mutant:empty is zero", want, got, Ok(Wide.zero))
			}
		}
	}

	dec_ok = |x| Digits.attos(x).map_ok(|a| Dec.from_attos(a.to_i128_wrap()))
	dec_int = Star.measure!("Dec.from_int_digits", || Dec.from_int_digits(list))
	Probe.check!("Dec.from_int_digits", budget(1, all.len()), dec_int.stats)
	want_dec_int = want_int.map_err(|_| OutOfRange).join_map(dec_ok)
	if dec_int.value != want_dec_int {
		crash "Dec.from_int_digits(${Str.inspect(snapshot)}) returned ${Str.inspect(dec_int.value)}, expected ${Str.inspect(want_dec_int)}"
	}
	dec_frac = Star.measure!("Dec.from_dec_digits", || Dec.from_dec_digits(pair))
	Probe.check!("Dec.from_dec_digits", budget(1, all.len()), dec_frac.stats)
	want_dec_frac = want_dec.map_err(|_| OutOfRange).join_map(dec_ok)
	if dec_frac.value != want_dec_frac {
		crash "Dec.from_dec_digits(${Str.inspect((whole, fraction))}) returned ${Str.inspect(dec_frac.value)}, expected ${Str.inspect(want_dec_frac)}"
	}
	match want_dec {
		Ok(x) => {
			Star.mark!(if (want_dec_frac == Err(OutOfRange)) "Dec rejected" else "Dec built")
			if x.exponent < -18 {
				Star.mark!("Dec past 18 fraction digits")
				# Dropping the digits past the eighteenth.
				truncated = Digits.decimal(whole, fraction.take_first(18)).map_err(|_| OutOfRange).join_map(dec_ok)
				kill!("mutant:fraction truncated", want_dec_frac, dec_frac.value, truncated)
			}
			if x.exponent < 0 and x.exponent >= -17 and fraction.len() < 18 {
				Star.mark!("Dec fraction")
				# Placing the fraction digits one place too far right.
				kill!("mutant:fraction scale off by ten", want_dec_frac, dec_frac.value, dec_ok({ significand: x.significand, exponent: x.exponent - 1 }))
			}
			if whole.is_empty() or fraction.is_empty() {
				Star.mark!("Dec one list empty")
				kill!("mutant:empty list rejected", want_dec_frac, dec_frac.value, Err(OutOfRange))
			}
		}
		Err(_) => {}
	}

	floats = Star.measure!(
		"float from digits",
		|| {
			i32: F32.from_int_digits(list),
			i64: F64.from_int_digits(list),
			d32: F32.from_dec_digits(pair),
			d64: F64.from_dec_digits(pair),
		},
	)
	Probe.check!("float from digits", budget(4, all.len()), floats.stats)
	results = [
		("F32.from_int_digits", Exact.f32, want_int, floats.value.i32.map_ok(|f| f.to_bits().to_u64())),
		("F64.from_int_digits", Exact.f64, want_int, floats.value.i64.map_ok(|f| f.to_bits())),
		("F32.from_dec_digits", Exact.f32, want_dec, floats.value.d32.map_ok(|f| f.to_bits().to_u64())),
		("F64.from_dec_digits", Exact.f64, want_dec, floats.value.d64.map_ok(|f| f.to_bits())),
	]
	for (name, fmt, want, got) in results {
		verdict = Digits.judge_float(want, got, fmt)
		if verdict != Correct {
			crash "${name} of ${Str.inspect((whole, fraction))} returned ${Str.inspect(got)}: ${Str.inspect(verdict)}"
		}
		match (want, got) {
			(Ok(x), Ok(bits)) => {
				Star.mark!(if (bits == 0) "${fmt.name} zero" else "${fmt.name} finite")
				if bits != 0 and !Digits.is_zero(x) {
					# Rounding toward zero instead of to nearest.
					kill_float!("mutant:rounds toward zero", want, fmt, got, Ok(toward_zero(bits)))
					kill_float!("mutant:rounds away from zero", want, fmt, got, Ok(bits + 1))
				}
				if bits == 0 and !Digits.is_zero(x) {
					Star.mark!("${fmt.name} underflow")
					kill_float!("mutant:underflow rejected", want, fmt, got, Err(OutOfRange))
				}
			}
			(Ok(_), Err(_)) => {
				Star.mark!("${fmt.name} overflow")
				kill_float!("mutant:overflow is infinity", want, fmt, got, Ok(Exact.infinity(Bool.False, fmt)))
			}
			_ => {}
		}
	}
	# Rounding only the first 17 (F64) or 9 (F32) significant digits.
	if input.flaw != 5 and input.sig.len() > 9 {
		Star.mark!("long significand")
		short = List.repeat(0, input.lead.to_u64()).concat(input.sig.take_first(9)).concat(List.repeat(0, input.sig.len() - 9 + input.trail.to_u64()))
		mutated = F32.from_int_digits(short).map_ok(|f| f.to_bits().to_u64())
		kill_float!("mutant:digits past the ninth ignored", want_int, Exact.f32, floats.value.i32.map_ok(|f| f.to_bits().to_u64()), mutated)
	}
	if list != snapshot {
		crash "a digits builtin changed its list"
	}
	Probe.control!(stats.entry_live_bytes)
	Fuzz.keep
}

example : Str, U16, List(U8), U8, U8 -> Fuzz.Example(Input)
example = |name, lead, sig, trail, point| Fuzz.example({ name, revision: "1", make: || { lead, sig, trail, point, flaw: 0, flaw_digit: 0, shape: 0 } })

property = Fuzz.target_with!({
	name: "convDigits",
	generator,
	examples: [
		example("empty", 0, [], 0, 0),
		example("zero", 0, [0], 0, 1),
		example("U8 maximum", 2, [2, 5, 5], 0, 5),
		example("U8 maximum plus one", 0, [2, 5, 6], 0, 1),
		example("I8 maximum", 0, [1, 2, 7], 0, 3),
		example("U16 maximum", 0, [6, 5, 5, 3, 5], 0, 5),
		example("I16 maximum", 0, [3, 2, 7, 6, 7], 0, 5),
		example("U32 maximum", 0, [4, 2, 9, 4, 9, 6, 7, 2, 9, 5], 0, 10),
		example("I32 maximum", 0, [2, 1, 4, 7, 4, 8, 3, 6, 4, 7], 0, 10),
		example("U64 maximum", 0, [1, 8, 4, 4, 6, 7, 4, 4, 0, 7, 3, 7, 0, 9, 5, 5, 1, 6, 1, 5], 0, 20),
		example("I64 maximum", 0, [9, 2, 2, 3, 3, 7, 2, 0, 3, 6, 8, 5, 4, 7, 7, 5, 8, 0, 7], 0, 19),
		example("U128 maximum", 0, [3, 4, 0, 2, 8, 2, 3, 6, 6, 9, 2, 0, 9, 3, 8, 4, 6, 3, 4, 6, 3, 3, 7, 4, 6, 0, 7, 4, 3, 1, 7, 6, 8, 2, 1, 1, 4, 5, 5], 0, 39),
		example("I128 maximum", 0, [1, 7, 0, 1, 4, 1, 1, 8, 3, 4, 6, 0, 4, 6, 9, 2, 3, 1, 7, 3, 1, 6, 8, 7, 3, 0, 3, 7, 1, 5, 8, 8, 4, 1, 0, 5, 7, 2, 7], 0, 39),
		example("past 2^128", 0, [3, 4, 0, 2, 8, 2, 3, 6, 6, 9, 2, 0, 9, 3, 8, 4, 6, 3, 4, 6, 3, 3, 7, 4, 6, 0, 7, 4, 3, 1, 7, 6, 8, 2, 1, 1, 4, 5, 6], 0, 39),
		example("Dec highest", 0, [1, 7, 0, 1, 4, 1, 1, 8, 3, 4, 6, 0, 4, 6, 9, 2, 3, 1, 7, 3, 1, 6, 8, 7, 3, 0, 3, 7, 1, 5, 8, 8, 4, 1, 0, 5, 7, 2, 7], 0, 21),
		example("one past Dec highest", 0, [1, 7, 0, 1, 4, 1, 1, 8, 3, 4, 6, 0, 4, 6, 9, 2, 3, 1, 7, 3, 1, 6, 8, 7, 3, 0, 3, 7, 1, 5, 8, 8, 4, 1, 0, 5, 7, 2, 8], 0, 21),
		example("nineteen fraction digits", 17, [1, 5], 0, 0),
		example("2^53 + 1, a tie", 0, [9, 0, 0, 7, 1, 9, 9, 2, 5, 4, 7, 4, 0, 9, 9, 3], 0, 16),
		example("F32 overflow threshold", 0, [3, 4, 0, 2, 8, 2, 3, 5, 6, 7, 7, 9, 7, 3, 3, 6, 6, 1, 6, 3, 7, 5, 3, 9, 3, 9, 5, 4, 5, 8, 1, 4, 2, 5, 6, 8, 4, 4, 8], 0, 39),
		example("half the smallest F32 subnormal", 45, [7, 0, 0, 6, 4, 9, 2, 3, 2, 1, 6, 2, 4, 0, 8, 5, 3, 5, 4, 6, 1, 8, 6, 4, 7, 9, 1, 6, 4, 4, 9, 5, 8], 0, 0),
		example("below half the smallest F64 subnormal", 323, [2, 4], 0, 0),
		# One above the F32 midpoint (2^24 + 1) * 2^40: its first nine digits round the other way.
		example("just above an F32 midpoint", 0, [1, 8, 4, 4, 6, 7, 4, 5, 1, 7, 3, 2, 2, 1, 1, 7, 9, 3, 9, 3], 0, 20),
		example("leading and trailing zeros", 45, [1], 45, 50),
		Fuzz.example({ name: "invalid digit", revision: "1", make: || { lead: 0, sig: [1, 2, 3], trail: 0, point: 1, flaw: 5, flaw_digit: 10, shape: 2 } }),
	],
	test!,
	show: |input| {
		all = digits(input)
		"${Str.inspect(input)} = ${Str.inspect(split(input, all))}"
	},
}).with_goals(
	Wide.types.map(|t| ["${t.name} built", "${t.name} rejected", "${t.name} maximum"]).join().concat([
		"invalid digit",
		"empty",
		"leading zeros past the width",
		"past 2^128",
		"Dec built",
		"Dec rejected",
		"Dec past 18 fraction digits",
		"Dec fraction",
		"Dec one list empty",
		"F32 zero",
		"F32 finite",
		"F32 underflow",
		"F32 overflow",
		"F64 finite",
		"F64 underflow",
		"long significand",
		"mutant:overflow wraps",
		"mutant:maximum rejected",
		"mutant:digit count limited",
		"mutant:invalid digit accepted",
		"mutant:empty is zero",
		"mutant:fraction truncated",
		"mutant:fraction scale off by ten",
		"mutant:empty list rejected",
		"mutant:rounds toward zero",
		"mutant:rounds away from zero",
		"mutant:underflow rejected",
		"mutant:overflow is infinity",
		"mutant:digits past the ninth ignored",
		"mutant:allocating conversion",
	]),
)

target = Star.suite([
	property,
	Bench.workload({
		name: "U128.from_int_digits",
		cases: [64.U64, 128, 256, 512, 1024, 2048],
		setup: |n| List.repeat(0.U8, n).concat([4, 2]),
		run: U128.from_int_digits,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "F64.from_dec_digits",
		cases: [64.U64, 128, 256, 512, 1024, 2048],
		setup: |n| (List.repeat(0.U8, n).concat([4, 2]), List.repeat(0.U8, n).concat([5])),
		run: F64.from_dec_digits,
		max_growth: Linear,
	}),
])
