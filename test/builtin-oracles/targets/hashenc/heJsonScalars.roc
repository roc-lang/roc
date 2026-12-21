app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import JsonDoc
import JsonRef
import OraclePolicy

## Exact JSON text for every scalar type, in a value position and as a dict
## key, and the key parsers for every key type.
##
## * Integers are written in plain decimal, Dec as its integer part, a point
##   and its fraction digits without trailing zeros (at least one digit),
##   Bool as `true`/`false`, and strings with the minimal escapes. The
##   expected text is computed here from the value, not by `to_str`.
## * F32 and F64: `Json.to_str_try` fails with `NaN`, `Infinity` or
##   `NegativeInfinity` for non-finite values, in a value or key position.
##   Finite values are written as JSON number literals that decode back to
##   the same bits.
## * A dict key is the scalar's text in quotes. Key parsers accept exactly
##   the JSON literal of their type (decimal integers without a sign for
##   unsigned types, `true`/`false`, JSON numbers for Dec and floats), after
##   string unescaping, within range, with no whitespace of any kind (JSON,
##   vertical tab, form feed, U+00A0, U+0085, U+2028) before or after it.
Input : { a : U64, b : U64, sel : U8, text : List(U8), edit : U8 }

wide : U64, U64 -> U128
wide = |a, b| a.to_u128().shl_wrap(64).bitwise_or(b.to_u128())

## Boundary values first, then the raw input.
pick : Input, I128, U128 -> I128
pick = |input, lo, hi| {
	raw = wide(input.a, input.b)
	span = hi.minus_wrap(lo.to_u128_wrap()).plus_wrap(1)
	match input.sel % 10 {
		0 => 0
		1 => 1
		2 => if (lo < 0) -1 else 2
		3 => lo
		4 => hi.to_i128_wrap()
		5 => lo + 1
		6 => hi.to_i128_wrap() - 1
		_ => if (span == 0) raw.to_i128_wrap() else lo.plus_wrap((raw % span).to_i128_wrap())
	}
}

## The Dec text: integer part, point, fraction without trailing zeros.
dec_text : I128 -> Str
dec_text = |attos| {
	negative = attos < 0
	magnitude = if (negative) attos.to_u128_wrap().bitwise_not() + 1 else attos.to_u128_wrap()
	scale = 1000000000000000000.U128
	whole = JsonDoc.u128_text(magnitude // scale)
	frac = JsonDoc.u128_text(magnitude % scale).to_utf8()
	padded = List.repeat('0', 18 - frac.len()).concat(frac)
	var $keep = padded.len()
	while $keep > 1 and padded.get($keep - 1) == Ok('0') {
		$keep = $keep - 1
	}
	trimmed = padded.take_first($keep)
	"${if (negative) "-" else ""}${whole}.${Str.from_utf8_lossy(trimmed)}"
}

quoted : Str -> Str
quoted = |s| Str.from_utf8_lossy(JsonRef.quote(s))

key_doc : Str -> Str
key_doc = |text| "{${quoted(text)}:0}"

## Edits 0-8 change the literal; 9-17 put whitespace before or after it
## (escaped where JSON strings require it), which no key literal allows.
key_edit_count : U8
key_edit_count = 18

## The decoded key text after an edit, and the raw text inside the quotes.
edit_key : Str, U8 -> { raw : Str, decoded : Str }
edit_key = |text, edit| match edit % key_edit_count {
	1 => { raw: "0${text}", decoded: "0${text}" }
	2 => { raw: "+${text}", decoded: "+${text}" }
	3 => { raw: " ${text}", decoded: " ${text}" }
	4 => { raw: "${text}.0", decoded: "${text}.0" }
	5 => { raw: "${text}e0", decoded: "${text}e0" }
	6 => { raw: "-${text}", decoded: "-${text}" }
	7 => {
		# Escape the last character as \u00XX; it decodes to the same text.
		bytes = text.to_utf8()
		last = bytes.last() ?? '0'
		{ raw: "${Str.from_utf8_lossy(bytes.drop_last(1))}\\u00${Str.from_utf8_lossy([JsonRef.hex_digit((last // 16).to_u32()), JsonRef.hex_digit((last % 16).to_u32())])}", decoded: text }
	}
	8 => { raw: "${text}0", decoded: "${text}0" }
	9 => { raw: "\\u000B${text}", decoded: "\u(0B)${text}" }
	10 => { raw: "${text}\\f", decoded: "${text}\u(0C)" }
	11 => { raw: "\u(A0)${text}", decoded: "\u(A0)${text}" }
	12 => { raw: "${text}\u(85)", decoded: "${text}\u(85)" }
	13 => { raw: "${text}\u(2028)", decoded: "${text}\u(2028)" }
	14 => { raw: "${text}\\t", decoded: "${text}\t" }
	15 => { raw: "\\n${text}", decoded: "\n${text}" }
	16 => { raw: "${text}\\r", decoded: "${text}\r" }
	17 => { raw: "${text} ", decoded: "${text} " }
	_ => { raw: text, decoded: text }
}

Verdict : [Correct, WrongText, WrongValue, AcceptedInvalid, SpuriousRejection]

judge_text : Str, Str -> Verdict
judge_text = |expected, actual| if (expected == actual) Correct else WrongText

judge_key : Try(I128, {}), Try(I128, [InvalidJson(Str)]) -> Verdict
judge_key = |expected, actual| match (expected, actual) {
	(Ok(x), Ok(y)) => if (x == y) Correct else WrongValue
	(Ok(_), Err(_)) => SpuriousRejection
	(Err(_), Ok(_)) => AcceptedInvalid
	(Err(_), Err(InvalidJson(m))) => if (m == "Invalid JSON") Correct else WrongValue
}

check! : Str, Verdict => {}
check! = |what, verdict| {
	if verdict != Correct {
		crash "${what}: ${Str.inspect(verdict)}"
	}
}

## One integer type: value text, key text, key parsing after an edit.
integer! : Str, Input, I128, U128, (I128 -> Str), (I128 -> Str), (Str -> Try(I128, [InvalidJson(Str)])) => {}
integer! = |name, input, lo, hi, encode, encode_key, parse_key| {
	n = pick(input, lo, hi)
	text = JsonDoc.i128_text(n)
	encoded = Star.measure!("encode integer", || encode(n))
	check!("${name} value ${text}", judge_text(text, encoded.value))
	if OraclePolicy.lss_violated(encoded.stats.allocs + encoded.stats.reallocs > 2 or encoded.stats.requested_bytes > 160) {
		crash "${name} encoding exceeded its budget: ${Str.inspect(encoded.stats)}"
	}
	check!("${name} key ${text}", judge_text(key_doc(text), encode_key(n)))
	{ raw, decoded } = edit_key(text, input.edit)
	expected = JsonDoc.integer(JNum(decoded), lo, hi)
	document = "{\"${raw}\":0}"
	parsed = Star.measure!("parse integer key", || parse_key(document))
	if OraclePolicy.lss_violated(parsed.stats.requested_bytes > 1024) {
		crash "${name} key parsing exceeded its budget: ${Str.inspect(parsed.stats)}"
	}
	check!("${name} key ${Str.inspect(raw)}", judge_key(expected, parsed.value))
	Star.mark!("${name}")
	if input.edit % key_edit_count >= 9 {
		Star.mark!("whitespace in a key")
		if judge_key(expected, Ok(n)) != AcceptedInvalid {
			crash "a key parser trimming whitespace went undetected"
		}
		Star.mark!("mutant:trim key whitespace")
	}
	if n == lo and lo < 0 and input.edit % key_edit_count == 6 {
		Star.mark!("${name} negative of the minimum")
	}
	if input.edit % key_edit_count == 6 and lo == 0 and n == 0 {
		if judge_key(expected, Ok(0)) != AcceptedInvalid {
			crash "an unsigned key accepting -0 went undetected"
		}
		Star.mark!("mutant:unsigned negative zero")
	}
	if n.to_u128_wrap() == hi and input.edit % key_edit_count == 8 {
		if judge_key(expected, Ok(n)) != AcceptedInvalid {
			crash "a key one decade past the maximum went undetected"
		}
		Star.mark!("mutant:accept out of range key")
	}
}

key_u8 : Str -> Try(I128, [InvalidJson(Str)])
key_u8 = |t| {
	r : Try(Dict(U8, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| (d.keys().first() ?? crash "key").to_i128())
}

key_i8 : Str -> Try(I128, [InvalidJson(Str)])
key_i8 = |t| {
	r : Try(Dict(I8, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| (d.keys().first() ?? crash "key").to_i128())
}

key_u16 : Str -> Try(I128, [InvalidJson(Str)])
key_u16 = |t| {
	r : Try(Dict(U16, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| (d.keys().first() ?? crash "key").to_i128())
}

key_i16 : Str -> Try(I128, [InvalidJson(Str)])
key_i16 = |t| {
	r : Try(Dict(I16, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| (d.keys().first() ?? crash "key").to_i128())
}

key_u32 : Str -> Try(I128, [InvalidJson(Str)])
key_u32 = |t| {
	r : Try(Dict(U32, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| (d.keys().first() ?? crash "key").to_i128())
}

key_i32 : Str -> Try(I128, [InvalidJson(Str)])
key_i32 = |t| {
	r : Try(Dict(I32, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| (d.keys().first() ?? crash "key").to_i128())
}

key_u64 : Str -> Try(I128, [InvalidJson(Str)])
key_u64 = |t| {
	r : Try(Dict(U64, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| (d.keys().first() ?? crash "key").to_i128())
}

key_i64 : Str -> Try(I128, [InvalidJson(Str)])
key_i64 = |t| {
	r : Try(Dict(I64, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| (d.keys().first() ?? crash "key").to_i128())
}

key_i128 : Str -> Try(I128, [InvalidJson(Str)])
key_i128 = |t| {
	r : Try(Dict(I128, U8), _)
	r = Json.parse(t)
	r.map_ok(|d| d.keys().first() ?? crash "key")
}

## Whether a float encoding failed exactly as required: the error for a
## non-finite value, success otherwise.
float_error_ok : Try({}, [Infinity, NaN, NegativeInfinity]), Try(Str, [Infinity, NaN, NegativeInfinity]) -> Bool
float_error_ok = |expected, actual| match (expected, actual) {
	(Err(e), Err(f)) => e == f
	(Ok(_), Ok(_)) => True
	_ => False
}

## A float in a value and key position.
float! : Str, Bool, Bool, Bool, Str, (Str -> Try(Str, [Infinity, NaN, NegativeInfinity])), (Str -> Try(Str, [Infinity, NaN, NegativeInfinity])), (Str -> Try(U64, [InvalidJson(Str)])), U64 => {}
float! = |name, nan, infinite, negative, _, value_text, key_text, decode_bits, bits| {
	expected_err = if (nan) Err(NaN) else if (infinite and negative) Err(NegativeInfinity) else if (infinite) Err(Infinity) else Ok({})
	for (position, result) in [("value", value_text("")), ("key", key_text(""))] {
		if !float_error_ok(expected_err, result) {
			crash "${name} ${position}: expected ${Str.inspect(expected_err)}, got ${Str.inspect(result)}"
		}
		match result {
			Err(_) => {}
			Ok(t) => {
				literal = if (position == "key") t.drop_prefix("{\"").drop_suffix("\":0}") else t
				match JsonRef.parse(literal.to_utf8(), False) {
					Ok(JNum(_)) => {}
					_ => crash "${name} ${position}: ${Str.inspect(t)} is not a JSON number literal"
				}
				match decode_bits(t) {
					Ok(back) => if back != bits {
						crash "${name} ${position}: ${t} decoded to bits ${back.to_str()}, expected ${bits.to_str()}"
					} else {}
					Err(_) => crash "${name} ${position}: ${t} did not decode"
				}
			}
		}
	}
	if nan {
		Star.mark!("${name} NaN")
		if float_error_ok(expected_err, Ok("NaN")) {
			crash "an encoded NaN went undetected"
		}
		Star.mark!("mutant:encode NaN")
	} else if infinite {
		Star.mark!(if (negative) "${name} negative infinity" else "${name} infinity")
	} else {
		Star.mark!("${name} finite")
	}
}

f32_of : Input -> F32
f32_of = |input| F32.from_bits(
	match input.sel % 10 {
		0 => 0
		1 => 0x80000000
		2 => 0x7F800000
		3 => 0xFF800000
		4 => 0x7FC00000
		5 => 1
		6 => 0x7F7FFFFF
		_ => input.a.to_u32_wrap()
	},
)

f64_of : Input -> F64
f64_of = |input| F64.from_bits(
	match input.sel % 10 {
		0 => 0
		1 => 0x8000000000000000
		2 => 0x7FF0000000000000
		3 => 0xFFF0000000000000
		4 => 0x7FF8000000000000
		5 => 1
		6 => 0x7FEFFFFFFFFFFFFF
		_ => input.a
	},
)

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.text.len() > 256 {
		return Fuzz.reject
	}
	integer!("U8", input, 0, 255, |n| Json.to_str(n.to_u8_wrap()), |n| Json.to_str(Dict.from_list([(n.to_u8_wrap(), 0.U8)])), key_u8)
	integer!("I8", input, -128, 127, |n| Json.to_str(n.to_i8_wrap()), |n| Json.to_str(Dict.from_list([(n.to_i8_wrap(), 0.U8)])), key_i8)
	integer!("U16", input, 0, 65535, |n| Json.to_str(n.to_u16_wrap()), |n| Json.to_str(Dict.from_list([(n.to_u16_wrap(), 0.U8)])), key_u16)
	integer!("I16", input, -32768, 32767, |n| Json.to_str(n.to_i16_wrap()), |n| Json.to_str(Dict.from_list([(n.to_i16_wrap(), 0.U8)])), key_i16)
	integer!("U32", input, 0, 4294967295, |n| Json.to_str(n.to_u32_wrap()), |n| Json.to_str(Dict.from_list([(n.to_u32_wrap(), 0.U8)])), key_u32)
	integer!("I32", input, -2147483648, 2147483647, |n| Json.to_str(n.to_i32_wrap()), |n| Json.to_str(Dict.from_list([(n.to_i32_wrap(), 0.U8)])), key_i32)
	integer!("U64", input, 0, 18446744073709551615, |n| Json.to_str(n.to_u64_wrap()), |n| Json.to_str(Dict.from_list([(n.to_u64_wrap(), 0.U8)])), key_u64)
	integer!("I64", input, -9223372036854775808, 9223372036854775807, |n| Json.to_str(n.to_i64_wrap()), |n| Json.to_str(Dict.from_list([(n.to_i64_wrap(), 0.U8)])), key_i64)
	integer!("I128", input, -170141183460469231731687303715884105728, 170141183460469231731687303715884105727, |n| Json.to_str(n), |n| Json.to_str(Dict.from_list([(n, 0.U8)])), key_i128)

	# U128 exceeds I128, so it gets its own path over the full range.
	u = match input.sel % 10 {
		0 => 0
		1 => 1
		3 => 340282366920938463463374607431768211455
		4 => 340282366920938463463374607431768211454
		_ => wide(input.a, input.b)
	}
	u_text = JsonDoc.u128_text(u)
	check!("U128 value", judge_text(u_text, Json.to_str(u)))
	check!("U128 key", judge_text(key_doc(u_text), Json.to_str(Dict.from_list([(u, 0.U8)]))))
	{ raw: u_raw, decoded: u_decoded } = edit_key(u_text, input.edit)
	u_expected = JsonDoc.magnitude(u_decoded.to_utf8())
	u_parsed : Try(Dict(U128, U8), _)
	u_parsed = Json.parse("{\"${u_raw}\":0}")
	match (u_expected, u_parsed.map_ok(|d| d.keys().first() ?? 0)) {
		(Ok(x), Ok(y)) if x == y => {}
		(Err(_), Err(InvalidJson("Invalid JSON"))) => {}
		(e, a) => crash "U128 key ${Str.inspect(u_raw)}: expected ${Str.inspect(e)}, got ${Str.inspect(a)}"
	}
	Star.mark!("U128")

	# Dec over its whole attos range.
	attos = pick(input, -170141183460469231731687303715884105728, 170141183460469231731687303715884105727)
	d = Dec.from_attos(attos)
	d_text = dec_text(attos)
	d_enc = Star.measure!("encode Dec", || Json.to_str(d))
	if OraclePolicy.lss_violated(d_enc.stats.allocs + d_enc.stats.reallocs > 4 or d_enc.stats.requested_bytes > 512) {
		crash "Dec encoding exceeded its budget: ${Str.inspect(d_enc.stats)}"
	}
	check!("Dec value", judge_text(d_text, d_enc.value))
	check!("Dec key", judge_text(key_doc(d_text), Json.to_str(Dict.from_list([(d, 0.U8)]))))
	d_parsed_m = Star.measure!(
		"parse Dec key",
		|| {
			r : Try(Dict(Dec, U8), _)
			r = Json.parse(key_doc(d_text))
			r
		},
	)
	if OraclePolicy.lss_violated(d_parsed_m.stats.allocs + d_parsed_m.stats.reallocs > 12 or d_parsed_m.stats.requested_bytes > 1024) {
		crash "Dec key parsing exceeded its budget: ${Str.inspect(d_parsed_m.stats)}"
	}
	d_parsed : Try(Dict(Dec, U8), _)
	d_parsed = d_parsed_m.value
	if d_parsed.map_ok(|m| m.keys().first() ?? 0) != Ok(d) {
		crash "Dec key ${d_text} did not decode to its value"
	}
	if d_text.ends_with(".0") {
		if judge_text(d_text, d_text.drop_suffix(".0")) == Correct {
			crash "a dropped Dec fraction went undetected"
		}
		Star.mark!("mutant:drop Dec point zero")
	}
	Star.mark!("Dec")

	# Bool and its keys.
	b = input.a % 2 == 1
	b_text = if (b) "true" else "false"
	enc_bool = Star.measure!("encode Bool", || Json.to_str(b))
	if OraclePolicy.lss_violated(enc_bool.stats.allocs + enc_bool.stats.reallocs > 2 or enc_bool.stats.requested_bytes > 128) {
		crash "Bool encoding exceeded its budget: ${Str.inspect(enc_bool.stats)}"
	}
	check!("Bool value", judge_text(b_text, enc_bool.value))
	check!("Bool key", judge_text(key_doc(b_text), Json.to_str(Dict.from_list([(b, 0.U8)]))))
	for (spelling, accepted) in [("true", Ok(True)), ("false", Ok(False)), ("True", Err({})), ("1", Err({})), (" true", Err({})), ("tr\\u0075e", Ok(True)), ("", Err({}))] {
		parsed : Try(Dict(Bool, U8), _)
		parsed = Json.parse("{\"${spelling}\":0}")
		match (accepted, parsed.map_ok(|m| m.keys().first() ?? crash "bool key")) {
			(Ok(x), Ok(y)) if x == y => {}
			(Err(_), Err(InvalidJson("Invalid JSON"))) => {}
			(e, a) => crash "Bool key ${Str.inspect(spelling)}: expected ${Str.inspect(e)}, got ${Str.inspect(a)}"
		}
	}
	Star.mark!("Bool")

	# Strings in a value and key position.
	s = Str.from_utf8_lossy(input.text)
	str_encoded = Star.measure!("encode string", || Json.to_str(s))
	check!("Str value", judge_text(quoted(s), str_encoded.value))
	steps = 64 - (s.count_utf8_bytes() * 6 + 2).count_leading_zero_bits().to_u64()
	if OraclePolicy.lss_violated(str_encoded.stats.allocs + str_encoded.stats.reallocs > steps + 4 or str_encoded.stats.requested_bytes > 24 * s.count_utf8_bytes() + 256) {
		crash "string encoding exceeded its budget: ${Str.inspect(str_encoded.stats)}"
	}
	check!("Str key", judge_text(key_doc(s), Json.to_str(Dict.from_list([(s, 0.U8)]))))
	s_parsed : Try(Dict(Str, U8), _)
	s_parsed = Json.parse(key_doc(s))
	if s_parsed.map_ok(|m| m.keys().first() ?? "") != Ok(s) {
		crash "Str key did not decode to its value"
	}
	# Sliced, spare-capacity, and 23/24B boundary JSON strings/keys, plus surrogates and NUL keys.
	for bstr in [s, "k".repeat(23), "k".repeat(24)] {
		q = quoted(bstr)
		q_slice_owner = "pad:${q}!"
		q_sliced = (q_slice_owner.drop_first_bytes(4) ?? crash "q slice front").drop_last_bytes(1) ?? crash "q slice back"
		q_spare = Str.with_capacity(q.count_utf8_bytes() + 32).concat(q)
		q_parsed_s : Try(Str, _)
		q_parsed_s = Json.parse(q_sliced)
		q_parsed_p : Try(Str, _)
		q_parsed_p = Json.parse(q_spare)
		if q_parsed_s != Ok(bstr) or q_parsed_p != Ok(bstr) or q_slice_owner != "pad:${q}!" {
			crash "Str JSON value failed on slice/spare/boundary for ${Str.inspect(bstr)}"
		}
		kd = key_doc(bstr)
		k_sliced = ("pad:${kd}!".drop_first_bytes(4) ?? crash "k slice front").drop_last_bytes(1) ?? crash "k slice back"
		k_spare = Str.with_capacity(kd.count_utf8_bytes() + 32).concat(kd)
		k_parsed_s : Try(Dict(Str, U8), _)
		k_parsed_s = Json.parse(k_sliced)
		k_parsed_p : Try(Dict(Str, U8), _)
		k_parsed_p = Json.parse(k_spare)
		if k_parsed_s.map_ok(|m| m.keys().first() ?? "") != Ok(bstr) or k_parsed_p.map_ok(|m| m.keys().first() ?? "") != Ok(bstr) {
			crash "Str JSON key failed on slice/spare/boundary for ${Str.inspect(bstr)}"
		}
	}
	surrogate_key : Try(Dict(Str, U8), _)
	surrogate_key = Json.parse("{\"\\uD83E\\uDD86\":0}")
	if surrogate_key.map_ok(|m| m.keys().first() ?? "") != Ok("🦆") {
		crash "paired surrogate JSON key failed"
	}
	nul_key : Try(Dict(Str, U8), _)
	nul_key = Json.parse("{\"a\\u0000b\":0}")
	if nul_key.map_ok(|m| m.keys().first() ?? "") != Ok("a\u(0000)b") {
		crash "NUL escape JSON key failed"
	}
	for lone in ["{\"\\uD800\":0}", "{\"\\uDC00\":0}", "{\"\\uD800a\":0}"] {
		lone_res : Try(Dict(Str, U8), _)
		lone_res = Json.parse(lone)
		if lone_res.is_ok() {
			crash "lone surrogate JSON key accepted: ${lone}"
		}
	}
	for bad_num in ["1e999", "01", "1_0", "+1", "1.", "abc", ""] {
		bad_doc = "{\"${bad_num}\":0}"
		bad_f32 : Try(Dict(F32, U8), _)
		bad_f32 = Json.parse(bad_doc)
		bad_f64 : Try(Dict(F64, U8), _)
		bad_f64 = Json.parse(bad_doc)
		bad_dec : Try(Dict(Dec, U8), _)
		bad_dec = Json.parse(bad_doc)
		if bad_f32.is_ok() or bad_f64.is_ok() or bad_dec.is_ok() {
			crash "malformed float/Dec JSON key accepted: ${bad_num}"
		}
	}
	if s.to_utf8().any(|c| c < 0x20 and c != 8 and c != 9 and c != 10 and c != 12 and c != 13) {
		Star.mark!("unicode escape")
		upper_hex = str_encoded.value.to_utf8().map(|c| if (c >= 'a' and c <= 'f') c - 32 else c) |> Str.from_utf8_lossy
		if upper_hex != str_encoded.value and judge_text(quoted(s), upper_hex) == Correct {
			crash "uppercase escapes went undetected"
		}
		Star.mark!("mutant:uppercase escape")
	}

	# The public Json text predicates and the field-name conversion.
	alphabet = "0123456789-+.eEx_aZ".to_utf8()
	numeric = Str.from_utf8_lossy(input.text.map(|c| alphabet.get(c.to_u64() % alphabet.len()) ?? '0').take_first(8))
	model_number = JsonRef.parse(numeric.to_utf8(), False) == Ok(JNum(numeric))
	# At most eight bytes, so every digit string fits the magnitude model.
	model_unsigned = JsonDoc.magnitude(numeric.to_utf8()).is_ok()
	model_signed = model_unsigned or (numeric.starts_with("-") and JsonDoc.magnitude(numeric.drop_prefix("-").to_utf8()).is_ok())
	predicates = [
		("is_json_number", Json.is_json_number(numeric), model_number),
		("is_json_scalar", Json.is_json_scalar(numeric), model_number),
		("is_json_unsigned_int_literal", Json.is_json_unsigned_int_literal(numeric), model_unsigned),
		("is_json_u64_literal", Json.is_json_u64_literal(numeric), model_unsigned),
		("is_json_signed_int_literal", Json.is_json_signed_int_literal(numeric), model_signed),
	]
	for (what, got, want) in predicates {
		if got != want {
			crash "Json.${what}(${Str.inspect(numeric)}) returned ${Str.inspect(got)}"
		}
	}
	for word in ["null", "true", "false", "nul", "True", ""] {
		if Json.is_json_scalar(word) != (word == "null" or word == "true" or word == "false") {
			crash "Json.is_json_scalar(${Str.inspect(word)}) is wrong"
		}
	}
	for c in input.text {
		if Json.is_json_digit(c) != (c >= '0' and c <= '9') or Json.is_json_digit_one_to_nine(c) != (c >= '1' and c <= '9') or Json.is_json_exponent_marker(c) != (c == 'e' or c == 'E') or Json.is_json_sign(c) != (c == '+' or c == '-') {
			crash "a Json byte predicate is wrong for ${c.to_str()}"
		}
	}
	Star.mark!(if (model_number) "number text" else "non-number text")
	if numeric.starts_with("0") and numeric.count_utf8_bytes() > 1 and numeric.to_utf8().all(|c| c >= '0' and c <= '9') {
		# Accepting a redundant leading zero contradicts the model.
		if Json.is_json_u64_literal(numeric) or model_unsigned {
			crash "a leading-zero integer literal went undetected"
		}
		Star.mark!("mutant:leading zero accepted")
	}
	snake = Str.from_utf8_lossy(input.text.map(|c| alphabet.get(c.to_u64() % alphabet.len()) ?? 'a').map(|c| if (c >= '0' and c <= '9') c + 49 else c))
	if Json.snake_to_camel(snake) != JsonDoc.camel(snake) {
		crash "Json.snake_to_camel(${Str.inspect(snake)}) returned ${Str.inspect(Json.snake_to_camel(snake))}, expected ${Str.inspect(JsonDoc.camel(snake))}"
	}
	first_upper = Str.from_utf8_lossy(input.text.update(0, |c| if (c >= 'a' and c <= 'z') c - 32 else c) ?? input.text)
	if Json.upper_first_ascii(s) != first_upper and s.to_utf8() == input.text {
		crash "Json.upper_first_ascii(${Str.inspect(s)}) returned ${Str.inspect(Json.upper_first_ascii(s))}"
	}
	if snake.to_utf8().keep_if(|c| c == '_').len() >= 2 {
		once = match snake.split_first("_") {
			Ok({ before, after }) => before.concat(Json.upper_first_ascii(after))
			Err(_) => snake
		}
		if once != JsonDoc.camel(snake) {
			if once == Json.snake_to_camel(snake) {
				crash "replacing only the first underscore went undetected"
			}
			Star.mark!("mutant:only the first underscore")
		}
	}
	Star.mark!("camel case")

	# A box is written and read as its contents.
	boxed = Box.box(s)
	check!("Box value", judge_text(quoted(s), Json.to_str(boxed)))
	unboxed : Try(Box(Str), _)
	unboxed = Json.parse(quoted(s))
	if unboxed.map_ok(Box.unbox) != Ok(s) {
		crash "a boxed string did not decode to its contents"
	}
	Star.mark!("Box")

	# Floats: errors for non-finite values, round trips otherwise.
	f = f32_of(input)
	float!(
		"F32",
		f.is_nan(),
		f.is_infinite(),
		f < 0,
		"",
		|_| Json.to_str_try(f),
		|_| Json.to_str_try(Dict.from_list([(f, 0.U8)])),
		|t| {
			if t.starts_with("{") {
				m : Try(Dict(F32, U8), _)
				m = Json.parse(t)
				m.map_ok(|x| (x.keys().first() ?? 0).to_bits().to_u64())
			} else {
				v : Try(F32, _)
				v = Json.parse(t)
				v.map_ok(|x| x.to_bits().to_u64())
			}
		},
		f.to_bits().to_u64(),
	)
	g = f64_of(input)
	float!(
		"F64",
		g.is_nan(),
		g.is_infinite(),
		g < 0,
		"",
		|_| Json.to_str_try(g),
		|_| Json.to_str_try(Dict.from_list([(g, 0.U8)])),
		|t| {
			if t.starts_with("{") {
				m : Try(Dict(F64, U8), _)
				m = Json.parse(t)
				m.map_ok(|x| (x.keys().first() ?? 0).to_bits())
			} else {
				v : Try(F64, _)
				v = Json.parse(t)
				v.map_ok(|x| x.to_bits())
			}
		},
		g.to_bits(),
	)
	Fuzz.keep
}

example : Str, U64, U64, U8, List(U8), U8 -> Fuzz.Example(Input)
example = |name, a, b, sel, text, edit| Fuzz.example({ name, revision: "1", make: || { a, b, sel, text, edit } })

every_ascii : List(U8)
every_ascii = List.from_iter((0.U8).until(128)).concat("é世🦆".to_utf8())

property = Fuzz.target_with!({
	name: "heJsonScalars",
	generator: { a: Fuzz.u64, b: Fuzz.u64, sel: Fuzz.u8, text: Fuzz.list(Fuzz.u8, 64) |> Fuzz.map(|bytes| bytes), edit: Fuzz.u8 }.Fuzz,
	examples: [
		example("zeros", 0, 0, 0, [], 0),
		example("negative zero keys", 0, 0, 0, [], 6),
		example("ones with a leading zero", 0, 0, 1, ['a'], 1),
		example("minus one with a plus sign", 0, 0, 2, ['"'], 2),
		example("minimums negated", 0, 0, 3, ['\\'], 6),
		example("maximums times ten", 0, 0, 4, [0x1F], 8),
		example("maximums with a space", 0, 0, 4, [0x7F], 3),
		example("near minimums with a fraction", 0, 0, 5, [8, 9, 10, 12, 13], 4),
		example("near maximums with an exponent", 0, 0, 6, [0], 5),
		example("escaped final digit", 12345, 678, 9, "é".to_utf8(), 7),
		example("every ASCII byte", 0x400921FB54442D18, 0x3FF0000000000000, 7, every_ascii, 0),
		example("float NaN", 0, 0, 4, [], 0),
		example("float infinities", 0, 0, 2, [], 0),
		example("float negative infinities", 0, 0, 3, [], 0),
		example("float subnormal", 1, 1, 5, [], 0),
		example("float maximum", 0, 0, 6, [], 0),
		example("float negative zero", 0, 0, 1, [], 0),
		example("raw float bits", 0x3DCCCCCD, 0x3FB999999999999A, 8, "x".to_utf8(), 0),
		example("leading zero literal", 0, 0, 9, [0, 1, 2], 0),
		example("leading plus literal", 0, 0, 9, [11, 1], 0),
		example("number text", 0, 0, 9, [1, 0, 12, 13, 2, 15, 14, 3], 0),
		example("snake case with underscores", 0, 0, 9, [18, 16, 18, 17, 17, 18, 16, 16], 0),
		example("lower first letter", 0, 0, 9, "abc_def".to_utf8(), 0),
		example("escaped vertical tab before a key", 0, 0, 1, [], 9),
		example("escaped form feed after a key", 0, 0, 1, [], 10),
		example("no-break space before a key", 0, 0, 1, [], 11),
		example("next line after a key", 0, 0, 4, [], 12),
		example("line separator after a key", 0, 0, 3, [], 13),
		example("escaped tab after a key", 0, 0, 1, [], 14),
		example("escaped line feed before a key", 0, 0, 1, [], 15),
		example("escaped carriage return after a key", 0, 0, 1, [], 16),
		example("space after a key", 0, 0, 1, [], 17),
	],
	test!,
	show: Str.inspect,
}).with_goals(
	["U8", "I8", "U16", "I16", "U32", "I32", "U64", "I64", "U128", "I128", "Dec", "Bool", "Box", "number text", "non-number text", "camel case", "mutant:leading zero accepted", "mutant:only the first underscore", "encode integer", "parse integer key", "encode string", "unicode escape", "whitespace in a key", "mutant:trim key whitespace"]
		.concat(["I8", "I16", "I32", "I64", "I128"].map(|t| "${t} negative of the minimum"))
		.concat(["F32", "F64"].join_map(|t| ["${t} NaN", "${t} infinity", "${t} negative infinity", "${t} finite"]))
		.concat(["mutant:unsigned negative zero", "mutant:accept out of range key", "mutant:drop Dec point zero", "mutant:uppercase escape", "mutant:encode NaN"]),
)

## Escaping visits each byte once, so encoding time is linear.
escaping = Bench.workload({
	name: "encode a string of control bytes",
	cases: [512, 1024, 2048, 4096, 8192, 16384],
	setup: |n| Str.from_utf8_lossy(List.repeat(0x01, n)),
	run: |s| Json.to_str(s).count_utf8_bytes(),
	max_growth: Linear,
})

## Dict keys are parsed once each, so decoding time is linear.
keys = Bench.workload({
	name: "decode U64 dict keys",
	cases: [128, 256, 512, 1024, 2048, 4096],
	setup: |n| Json.to_str(List.from_iter((0.U64).until(n)).fold(Dict.empty(), |d, i| d.insert(i * 7919, 0.U8))),
	run: |text| {
		parsed : Try(Dict(U64, U8), _)
		parsed = Json.parse(text)
		parsed.map_ok(Dict.len) ?? 0
	},
	max_growth: Linear,
})

target = Star.suite([property, escaping, keys])
