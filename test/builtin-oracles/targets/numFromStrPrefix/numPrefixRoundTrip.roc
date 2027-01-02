app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import NumText
import Prefix
import OraclePolicy

## Random values of all thirteen numeric types, rendered by `to_str` and by
## `Str.inspect`, then followed by a terminator from `", ]\n"` and an arbitrary
## tail (possibly non-UTF-8 for `List(U8)`). The prefix parsers must return
## the original value (floats bit for bit, NaN as NaN) with exactly the
## terminator and tail as `rest`, and the `Str` and `List(U8)` forms must
## agree.
Case : { a : U64, b : U64, terminator : U8, tail : List(U8) }

generator : Fuzz.Generator(Case)
generator = {
	a: Fuzz.u64,
	b: Fuzz.u64,
	terminator: Fuzz.u8_in(0, 3),
	tail: Prefix.pieces(4),
}.Fuzz

Verdict : [ChangedValue, LostRest, Correct]

judge : a, a, (a, a -> Bool), List(U8), List(U8) -> Verdict
judge = |expected, actual, same, expected_rest, actual_rest|
	if !same(expected, actual) {
		ChangedValue
	} else if expected_rest != actual_rest {
		LostRest
	} else {
		Correct
	}

## Compare to the original typed value, so matching bugs in the whole
## and prefix parsers cannot hide an incorrect round trip.
round_trip! : Str, a, Str, Case, Prefix.Ops(a), (a, a -> Bool) => {}
round_trip! = |label, expected, text, case, ops, same| {
	terminator = NumText.terminators.get(case.terminator.to_u64()) ?? crash "invalid terminator"
	after = [terminator].concat(case.tail)
	joined = text.to_utf8().concat(after)
	match (ops.from_str)(text) {
		Ok(v) if same(v, expected) => {}
		_ => crash "${label}.from_str failed to recover the original value from ${Str.inspect(text)}"
	}
	{ value: result, stats } = Star.measure!("parse bytes", || (ops.utf8_prefix)(joined))
	if OraclePolicy.lss_violated(stats.allocs != 0 or stats.requested_bytes != 0) {
		crash "${label}: parsing the rendered value allocated"
	}
	match result {
		Ok({ value, rest }) => {
			if judge(expected, value, same, after, rest) != Correct {
				crash "${label}: ${Str.inspect(text)} parsed back as ${(ops.render)(value)}, rest ${Str.inspect(rest)}, expected ${Str.inspect(after)}"
			}
			if judge(expected, value, same, after, rest.drop_first(1)) != LostRest {
				crash "consuming the terminator went undetected"
			}
			Star.mark!("mutant:lost terminator")
			if !case.tail.is_empty() {
				if judge(expected, value, same, after, rest.take_first(1)) != LostRest {
					crash "truncating the suffix went undetected"
				}
				Star.mark!("mutant:lost tail")
			}
		}
		Err(e) => crash "${label}: prefix parse of ${NumText.show_bytes(joined)} failed with ${Str.inspect(e)}"
	}
	match Str.from_utf8(joined) {
		Ok(s) => {
			str_obs = Prefix.observe_str((ops.str_prefix)(s), ops.render)
			list_obs = Prefix.observe_list(result, ops.render)
			if str_obs != list_obs {
				crash "${label}: Str and List(U8) prefix parsers disagree on ${Str.inspect(s)}"
			}
			Star.mark!("UTF-8")
		}
		Err(_) => Star.mark!("invalid UTF-8")
	}
}

eq : a, a -> Bool where [a.is_eq : a, a -> Bool]
eq = |x, y| x == y

same_f32 : F32, F32 -> Bool
same_f32 = |x, y| if (x.is_nan()) y.is_nan() else x.to_bits() == y.to_bits()

same_f64 : F64, F64 -> Bool
same_f64 = |x, y| if (x.is_nan()) y.is_nan() else x.to_bits() == y.to_bits()

f32_bits : F32 -> Str
f32_bits = |v| v.to_bits().to_str()

f64_bits : F64 -> Str
f64_bits = |v| v.to_bits().to_str()

both! : Str, a, Case, Prefix.Ops(a), (a, a -> Bool) => {}
both! = |label, value, case, ops, same| {
	round_trip!(label, value, (ops.render)(value), case, ops, same)
}

check! : Case => {}
check! = |case| {
	a = case.a
	b = case.b
	wide = a.to_u128() * 18446744073709551616 + b.to_u128()
	both!("U8", a.to_u8_wrap(), case, Prefix.int_ops(U8.from_str, U8.from_str_prefix, U8.from_utf8_prefix, U8.to_str), eq)
	both!("I8", a.to_i8_wrap(), case, Prefix.int_ops(I8.from_str, I8.from_str_prefix, I8.from_utf8_prefix, I8.to_str), eq)
	both!("U16", a.to_u16_wrap(), case, Prefix.int_ops(U16.from_str, U16.from_str_prefix, U16.from_utf8_prefix, U16.to_str), eq)
	both!("I16", a.to_i16_wrap(), case, Prefix.int_ops(I16.from_str, I16.from_str_prefix, I16.from_utf8_prefix, I16.to_str), eq)
	both!("U32", a.to_u32_wrap(), case, Prefix.int_ops(U32.from_str, U32.from_str_prefix, U32.from_utf8_prefix, U32.to_str), eq)
	both!("I32", a.to_i32_wrap(), case, Prefix.int_ops(I32.from_str, I32.from_str_prefix, I32.from_utf8_prefix, I32.to_str), eq)
	both!("U64", a, case, Prefix.int_ops(U64.from_str, U64.from_str_prefix, U64.from_utf8_prefix, U64.to_str), eq)
	both!("I64", a.to_i64_wrap(), case, Prefix.int_ops(I64.from_str, I64.from_str_prefix, I64.from_utf8_prefix, I64.to_str), eq)
	both!("U128", wide, case, Prefix.int_ops(U128.from_str, U128.from_str_prefix, U128.from_utf8_prefix, U128.to_str), eq)
	both!("I128", wide.to_i128_wrap(), case, Prefix.int_ops(I128.from_str, I128.from_str_prefix, I128.from_utf8_prefix, I128.to_str), eq)
	# Str.inspect renders integers the same way; check it round-trips too.
	round_trip!("I128 inspect", wide.to_i128_wrap(), Str.inspect(wide.to_i128_wrap()), case, Prefix.int_ops(I128.from_str, I128.from_str_prefix, I128.from_utf8_prefix, I128.to_str), eq)
	f32 = F32.from_bits(a.to_u32_wrap())
	f64 = F64.from_bits(a)
	f32_ops = Prefix.int_ops(F32.from_str, F32.from_str_prefix, F32.from_utf8_prefix, f32_bits)
	f64_ops = Prefix.int_ops(F64.from_str, F64.from_str_prefix, F64.from_utf8_prefix, f64_bits)
	round_trip!("F32", f32, f32.to_str(), case, f32_ops, same_f32)
	round_trip!("F64", f64, f64.to_str(), case, f64_ops, same_f64)
	round_trip!("F32 inspect", f32, Str.inspect(f32), case, f32_ops, same_f32)
	round_trip!("F64 inspect", f64, Str.inspect(f64), case, f64_ops, same_f64)
	dec_ops = Prefix.dec_ops
	dec = Dec.from_attos(wide.to_i128_wrap())
	round_trip!("Dec", dec, dec.to_str(), case, dec_ops, eq)
	round_trip!("Dec inspect", dec, Str.inspect(dec), case, dec_ops, eq)
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.terminator > 3 or case.tail.len() > 256 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| check!(case))
	if case.a == 0x8000000000000000 {
		if judge(F64.from_bits(case.a), 0.0, same_f64, case.tail, case.tail) != ChangedValue {
			crash "negative zero losing its sign went undetected"
		}
		Star.mark!("mutant:lost zero sign")
	}
	if case.a == 0x80000000 {
		if judge(F32.from_bits(0x80000000), 0.0, same_f32, case.tail, case.tail) != ChangedValue {
			crash "F32 negative zero losing its sign went undetected"
		}
		Star.mark!("mutant:lost F32 zero sign")
	}
	Fuzz.keep
}

property = Fuzz.target_with!({
	examples: [
		("zero", 0.U64, 0.U64, 0.U8, []),
		("all bits set", U64.highest, U64.highest, 1, [255.U8]),
		("negative zero", 0x8000000000000000, 0, 2, "more".to_utf8()),
		("infinity", 0x7ff0000000000000, 9, 3, "🦆".to_utf8()),
		("subnormals", 1, 2, 0, [128]),
		("heap suffix", 0x3ff0000000000000, U64.highest, 1, List.repeat('a', 64)),
		# The signed extremes of each narrower width, the F32 negative zero
		# and, with all low bits set, the I128 maximum.
		("I8 extremes", 0x7f, 0x80, 0, []),
		("I8 minimum", 0x80, 0, 1, []),
		("I16 maximum", 0x7fff, 0, 2, []),
		("I16 minimum", 0x8000, 0, 3, []),
		("I32 maximum", 0x7fffffff, 0, 0, []),
		("I32 minimum and F32 negative zero", 0x80000000, 0, 1, "more".to_utf8()),
		("I64 and I128 maximum", 0x7fffffffffffffff, U64.highest, 2, []),
	].map(|(name, a, b, terminator, tail)| Fuzz.example({ name, revision: "1", make: || { a, b, terminator, tail } })),
	name: "numPrefixRoundTrip",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(["parse bytes", "UTF-8", "invalid UTF-8", "mutant:lost terminator", "mutant:lost tail", "mutant:lost zero sign", "mutant:lost F32 zero sign"])

target = Star.suite([
	property,
	Bench.workload({
		name: "suffix length",
		cases: [128.U64, 256, 512, 1024, 2048, 4096, 8192],
		setup: |n| "42,".concat(Str.repeat("a", n)),
		run: U64.from_str_prefix,
		max_growth: Constant,
	}),
])
