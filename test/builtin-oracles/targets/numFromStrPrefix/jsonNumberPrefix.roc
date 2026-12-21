app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import NumText
import JsonGrammar
import Prefix
import OraclePolicy

## The builtin Json number decoders, which now scan with the numeric prefix
## parsers (roc-lang/roc#11705).
##
## * Values of every numeric type encoded with `Json.to_str` decode back to
##   the same value.
## * Random number-like text, including Roc-only continuations (`1_0`, `0x1`,
##   `inf`, `+1`, `1.` for integers, `1e5` for integers), decodes iff the text
##   between JSON whitespace is a JSON number literal of the type's family
##   (`-?(0|[1-9]D*)` for integers, without `-` for unsigned ones, plus
##   fraction and exponent for floats and Dec) that `T.from_str` accepts, and
##   then to `T.from_str` of that literal.
##
## Dec keeps its own Json number path (it does not use the prefix parsers),
## so only its `Json.to_str` round trip is checked here. That path rejects a
## zero whose exponent does not fit in 64 bits (`0e99999999999999999999`),
## which `Dec.from_str` accepts as 0.
Case : { body : List(U8), lead : U8, trail : U8, a : U64, b : U64 }

generator : Fuzz.Generator(Case)
generator = {
	body: Fuzz.map2(Prefix.token_pieces(6), Prefix.pieces(3), List.concat),
	lead: Fuzz.u8_in(0, 7),
	trail: Fuzz.u8_in(0, 7),
	a: Fuzz.u64,
	b: Fuzz.u64,
}.Fuzz

whitespace : U8 -> List(U8)
whitespace = |n| match n {
	0 | 1 | 2 | 3 => []
	4 => [' ']
	5 => ['\n', ' ']
	6 => ['\t']
	_ => ['\r', '\n']
}

Verdict : [Correct, ChangedNumber, RejectedValid, AcceptedInvalid]

judge : Try(Str, [Rejected]), Try(Str, [Rejected]) -> Verdict
judge = |expected, actual| match (expected, actual) {
	(Ok(a), Ok(b)) => if (a == b) Correct else ChangedNumber
	(Ok(_), Err(_)) => RejectedValid
	(Err(_), Ok(_)) => AcceptedInvalid
	(Err(_), Err(_)) => Correct
}

## Decode `text` as `T` and compare with the grammar-and-`from_str` oracle.
check_text! : Str, Str, [UnsignedInt, SignedInt, Number], (Str -> Try(a, [InvalidJson(Str)])), (Str -> Try(a, [BadNumStr])), (a -> Str) => {}
check_text! = |label, text, family, parse, from_str, render| {
	{ value: decoded, stats } = Star.measure!("parse scalar", || parse(text))
	# Prefix parsing returns a scalar and a view of the remaining input, so a
	# successful parse needs no heap buffer. Rejections return either static
	# `"Invalid JSON"` (0 allocations) or `#13917`'s formatted `"Expected ..."`
	# diagnostic message on well-formed rejected values (bounded allocations).
	match decoded {
		Ok(_) => if OraclePolicy.lss_violated(stats.allocs != 0 or stats.requested_bytes != 0) {
			crash "${label}: JSON number parsing allocated on ${Str.inspect(text)}: ${Str.inspect(stats)}"
		}
		Err(InvalidJson(msg)) => if Str.starts_with(msg, "Expected ") {
			if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 4 or stats.requested_bytes > 4 * text.count_utf8_bytes() + 256) {
				crash "${label}: JSON number rejection exceeded error-message budget on ${Str.inspect(text)}: ${Str.inspect(msg)}, ${Str.inspect(stats)}"
			}
		} else if OraclePolicy.lss_violated(stats.allocs != 0 or stats.requested_bytes != 0) {
			crash "${label}: JSON syntax rejection allocated on ${Str.inspect(text)}: ${Str.inspect(msg)}, ${Str.inspect(stats)}"
		}
	}
	literal = JsonGrammar.core(text.to_utf8())
	expected = if JsonGrammar.is_json_literal(literal, family) {
		match Str.from_utf8(literal) {
			Ok(s) => match from_str(s) {
				Ok(v) => Ok(render(v))
				Err(_) => Err(Rejected)
			}
			Err(_) => Err(Rejected)
		}
	} else {
		Err(Rejected)
	}
	got = match decoded {
		Ok(v) => Ok(render(v))
		Err(_) => Err(Rejected)
	}
	if judge(expected, got) != Correct {
		crash "${label}: Json.parse(${Str.inspect(text)}) = ${Str.inspect(got)}, expected ${Str.inspect(expected)}"
	}
	slice_owner = "pad:${text}!"
	sliced_text = (slice_owner.drop_first_bytes(4) ?? crash "num slice front").drop_last_bytes(1) ?? crash "num slice back"
	spare_text = Str.with_capacity(text.count_utf8_bytes() + 32).concat(text)
	for (shape_name, variant) in [("slice", sliced_text), ("spare", spare_text)] {
		var_dec = parse(variant)
		var_got = match var_dec {
			Ok(v) => Ok(render(v))
			Err(_) => Err(Rejected)
		}
		if judge(expected, var_got) != Correct {
			crash "${label} (${shape_name}): Json.parse(${Str.inspect(variant)}) = ${Str.inspect(var_got)}, expected ${Str.inspect(expected)}"
		}
	}
	if slice_owner != "pad:${text}!" {
		crash "${label}: sliced parse mutated owner"
	}
	match got {
		Ok(value) => {
			if judge(expected, Err(Rejected)) != RejectedValid {
				crash "rejecting a valid JSON number went undetected"
			}
			Star.mark!("mutant:reject valid")
			if value != "0" {
				if judge(expected, Ok("0")) != ChangedNumber {
					crash "dropping the numeric magnitude went undetected"
				}
				Star.mark!("mutant:zero magnitude")
			}
			if literal == "1E+2".to_utf8() {
				if judge(expected, Err(Rejected)) != RejectedValid {
					crash "rejecting an uppercase or signed exponent went undetected"
				}
				Star.mark!("mutant:reject exponent spelling")
			}
			# Narrowing an F64 result rounds this F32 tie a second time.
			if label == "F32" and literal == f32_tie.to_utf8() {
				if judge(expected, Ok("1065353216")) != ChangedNumber {
					crash "double rounding through F64 went undetected"
				}
				Star.mark!("mutant:double rounding")
			}
		}
		Err(Rejected) => {
			if literal == "1_0".to_utf8() {
				if judge(expected, Ok("10")) != AcceptedInvalid {
					crash "accepting a Roc-only literal went undetected"
				}
				Star.mark!("mutant:allow separators")
			}
			if literal == "1,2".to_utf8() {
				if judge(expected, Ok("1")) != AcceptedInvalid {
					crash "ignoring the remainder of the document went undetected"
				}
				Star.mark!("mutant:allow suffix")
			}
			# Roc literals that JSON rejects: an exponent or a zero fraction
			# on an integer, a missing integer part, and non-JSON whitespace.
			for (roc_only, value, goal) in [("1e2", "100", "mutant:integer exponent"), ("2.0", "2", "mutant:integer fraction"), (".5", "0", "mutant:leading point"), ("\u(0C)1", "1", "mutant:non-JSON whitespace")] {
				if literal == roc_only.to_utf8() {
					if judge(expected, Ok(value)) != AcceptedInvalid {
						crash "${goal} went undetected"
					}
					Star.mark!(goal)
				}
			}
		}
	}
}

## The F32 midpoint between 1 and its successor, plus 1e-38.
f32_tie : Str
f32_tie = "1.00000005960464477539062500000000000001"

f32_bits : F32 -> Str
f32_bits = |v| v.to_bits().to_str()

f64_bits : F64 -> Str
f64_bits = |v| v.to_bits().to_str()

parse_u8 : Str -> Try(U8, _)
parse_u8 = |s| Json.parse(s)

parse_i8 : Str -> Try(I8, _)
parse_i8 = |s| Json.parse(s)

parse_u16 : Str -> Try(U16, _)
parse_u16 = |s| Json.parse(s)

parse_i16 : Str -> Try(I16, _)
parse_i16 = |s| Json.parse(s)

parse_u32 : Str -> Try(U32, _)
parse_u32 = |s| Json.parse(s)

parse_i32 : Str -> Try(I32, _)
parse_i32 = |s| Json.parse(s)

parse_u64 : Str -> Try(U64, _)
parse_u64 = |s| Json.parse(s)

parse_i64 : Str -> Try(I64, _)
parse_i64 = |s| Json.parse(s)

parse_u128 : Str -> Try(U128, _)
parse_u128 = |s| Json.parse(s)

parse_i128 : Str -> Try(I128, _)
parse_i128 = |s| Json.parse(s)

parse_f32 : Str -> Try(F32, _)
parse_f32 = |s| Json.parse(s)

parse_f64 : Str -> Try(F64, _)
parse_f64 = |s| Json.parse(s)

parse_dec : Str -> Try(Dec, _)
parse_dec = |s| Json.parse(s)

check_texts! : Str => {}
check_texts! = |text| {
	check_text!("U8", text, UnsignedInt, parse_u8, U8.from_str, U8.to_str)
	check_text!("I8", text, SignedInt, parse_i8, I8.from_str, I8.to_str)
	check_text!("U16", text, UnsignedInt, parse_u16, U16.from_str, U16.to_str)
	check_text!("I16", text, SignedInt, parse_i16, I16.from_str, I16.to_str)
	check_text!("U32", text, UnsignedInt, parse_u32, U32.from_str, U32.to_str)
	check_text!("I32", text, SignedInt, parse_i32, I32.from_str, I32.to_str)
	check_text!("U64", text, UnsignedInt, parse_u64, U64.from_str, U64.to_str)
	check_text!("I64", text, SignedInt, parse_i64, I64.from_str, I64.to_str)
	check_text!("U128", text, UnsignedInt, parse_u128, U128.from_str, U128.to_str)
	check_text!("I128", text, SignedInt, parse_i128, I128.from_str, I128.to_str)
	check_text!("F32", text, Number, parse_f32, F32.from_str, f32_bits)
	check_text!("F64", text, Number, parse_f64, F64.from_str, f64_bits)
}

## `Json.to_str` output of a value decodes back to it.
round_trip! = |label, value, parse, render| {
	encoded = Json.to_str(value)
	match parse(encoded) {
		Ok(back) if render(back) == render(value) => {}
		Ok(back) => crash "${label}: ${render(value)} encoded as ${Str.inspect(encoded)} decoded as ${render(back)}"
		Err(_) => crash "${label}: ${render(value)} encoded as ${Str.inspect(encoded)} did not decode"
	}
}

## Floats encode through `Json.to_str_try`, which rejects non-finite values.
float_round_trip! = |label, value, finite, parse, render| match Json.to_str_try(value) {
	Ok(encoded) => match parse(encoded) {
		Ok(back) if render(back) == render(value) => {}
		Ok(back) => crash "${label}: ${render(value)} encoded as ${Str.inspect(encoded)} decoded as ${render(back)}"
		Err(_) => crash "${label}: ${render(value)} encoded as ${Str.inspect(encoded)} did not decode"
	}
	Err(_) => if (finite) crash "${label}: finite ${render(value)} could not be encoded" else {}
}

check! : Case => {}
check! = |case| {
	text = Str.from_utf8_lossy(whitespace(case.lead).concat(case.body).concat(whitespace(case.trail)))
	check_texts!(text)
	a = case.a
	wide = a.to_u128() * 18446744073709551616 + case.b.to_u128()
	round_trip!("U8", a.to_u8_wrap(), parse_u8, U8.to_str)
	round_trip!("I8", a.to_i8_wrap(), parse_i8, I8.to_str)
	round_trip!("U16", a.to_u16_wrap(), parse_u16, U16.to_str)
	round_trip!("I16", a.to_i16_wrap(), parse_i16, I16.to_str)
	round_trip!("U32", a.to_u32_wrap(), parse_u32, U32.to_str)
	round_trip!("I32", a.to_i32_wrap(), parse_i32, I32.to_str)
	round_trip!("U64", a, parse_u64, U64.to_str)
	round_trip!("I64", a.to_i64_wrap(), parse_i64, I64.to_str)
	round_trip!("U128", wide, parse_u128, U128.to_str)
	round_trip!("I128", wide.to_i128_wrap(), parse_i128, I128.to_str)
	f32 = F32.from_bits(a.to_u32_wrap())
	float_round_trip!("F32", f32, f32.is_finite(), parse_f32, f32_bits)
	f64 = F64.from_bits(a)
	float_round_trip!("F64", f64, f64.is_finite(), parse_f64, f64_bits)
	magnitude = wide % 170141183460469231731687303715884105728
	match Dec.from_str(NumText.scaled_text(case.b % 2 == 0, magnitude)) {
		Ok(dec) => round_trip!("Dec", dec, parse_dec, Dec.to_str)
		Err(_) => crash "canonical Dec text was rejected"
	}
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.body.len() > 1024 or case.lead > 7 or case.trail > 7 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| check!(case))
	Fuzz.keep
}

property = Fuzz.target_with!({
	examples: [
		("zero", "0", 0.U64),
		("negative zero", "-0", 0x8000000000000000),
		("decimal", "-123.4e-2", 0x3ff0000000000000),
		("unsigned", "18446744073709551615", U64.highest),
		("negative", "-128", 0x7ff0000000000000),
		("overflow", "1e999", 0.U64),
		("trailing scalar", "1,2", 2),
		("leading zero", "01", 3),
		("leading plus", "+1", 4),
		("separator", "1_0", 5),
		("special", "inf", 6),
		("hex", "0x1", 7),
		("incomplete fraction", "1.", 8),
		("incomplete exponent", "1e-", 9),
		("integer exponent", "1e2", 10),
		("integer fraction", "2.0", 11),
		("exponent spelling", "1E+2", 12),
		("leading point", ".5", 13),
		("form feed", "\u(0C)1", 14),
		("F32 tie plus a distant bit", f32_tie, 15),
		("F32 overflow", "1e39", 16),
		("inline boundary 23B", "                   1234", 17),
		("heap boundary 24B", "                    1234", 18),
	].map(|(name, text, a)| Fuzz.example({ name, revision: "1", make: || { body: text.to_utf8(), lead: 6.U8, trail: 7.U8, a, b: 3.U64 } })),
	name: "jsonNumberPrefix",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(["parse scalar", "mutant:reject valid", "mutant:zero magnitude", "mutant:allow separators", "mutant:allow suffix", "mutant:reject exponent spelling", "mutant:integer exponent", "mutant:integer fraction", "mutant:leading point", "mutant:non-JSON whitespace", "mutant:double rounding"])

target = Star.suite([
	property,
	Bench.workload({
		name: "JSON fraction",
		cases: [128.U64, 256, 512, 1024, 2048, 4096, 8192],
		setup: |n| "0.".concat(Str.repeat("1", n)),
		run: parse_f64,
		max_growth: Linear,
	}),
])
