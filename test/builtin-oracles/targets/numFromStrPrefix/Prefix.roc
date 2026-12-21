import pf.Fuzz
import pf.Star
import NumText
import FloatOracle
import OraclePolicy

Prefix :: {}.{
	# Shared input shape and property checks for the numeric prefix-parser
	# targets. The generic checks take the parsers of one type as a record, so
	# the same property runs over every numeric type.

	## One generated input: the body under test (a run of token pieces, then
	## any pieces), a tail used by the round-trip property, and a terminator
	## selector. `use_raw` switches the body to fully random bytes.
	Case : { body : List(U8), raw : List(U8), use_raw : Bool, tail : List(U8), terminator : U8 }

	case_generator : Fuzz.Generator(Case)
	case_generator = {
		body: Fuzz.map2(token_pieces(8), pieces(6), List.concat),
		raw: Fuzz.list(Fuzz.u8, 256),
		use_raw: Fuzz.map(Fuzz.u8_in(0, 15), |n| n == 0),
		tail: pieces(4),
		terminator: Fuzz.u8_in(0, 3),
	}.Fuzz

	token_pieces : U64 -> Fuzz.Generator(List(U8))
	token_pieces = |max| Fuzz.map(Fuzz.list(Fuzz.map2(Fuzz.u8_in(0, 13), Fuzz.u64, NumText.token_piece), max), List.join)

	pieces : U64 -> Fuzz.Generator(List(U8))
	pieces = |max| Fuzz.map(Fuzz.list(Fuzz.map2(Fuzz.u8_in(0, 19), Fuzz.u64, NumText.piece), max), List.join)

	input : Case -> List(U8)
	input = |case| if (case.use_raw) case.raw else case.body

	show_case : Case -> Str
	show_case = |case| "input=${NumText.show_bytes(input(case))} raw_bytes=${Str.inspect(input(case))} tail=${NumText.show_bytes(case.tail)}"

	## A prefix-parse result reduced to comparable data: the rendered value and
	## the bytes of `rest`, or the error.
	Obs : [Parsed(Str, List(U8)), NotANumber, OutOfRange]

	observe_str : Try({ value : a, rest : Str }, [OutOfRange, NotANumber]), (a -> Str) -> Obs
	observe_str = |result, render| match result {
		Ok({ value, rest }) => Parsed(render(value), rest.to_utf8())
		Err(NotANumber) => NotANumber
		Err(OutOfRange) => OutOfRange
	}

	observe_list : Try({ value : a, rest : List(U8) }, [OutOfRange, NotANumber]), (a -> Str) -> Obs
	observe_list = |result, render| match result {
		Ok({ value, rest }) => Parsed(render(value), rest)
		Err(NotANumber) => NotANumber
		Err(OutOfRange) => OutOfRange
	}

	show_obs : Obs -> Str
	show_obs = |obs| match obs {
		Parsed(text, rest) => "Ok(${text}, rest=${NumText.show_bytes(rest)})"
		NotANumber => "Err(NotANumber)"
		OutOfRange => "Err(OutOfRange)"
	}

	## The parsers of one numeric type.
	Ops(a) : {
		from_str : Str -> Try(a, [BadNumStr]),
		str_prefix : Str -> Try({ value : a, rest : Str }, [OutOfRange, NotANumber]),
		utf8_prefix : List(U8) -> Try({ value : a, rest : List(U8) }, [OutOfRange, NotANumber]),
		render : a -> Str,
	}

	## Bundle one type's parsers.
	int_ops : (Str -> Try(a, [BadNumStr])), (Str -> Try({ value : a, rest : Str }, [OutOfRange, NotANumber])), (List(U8) -> Try({ value : a, rest : List(U8) }, [OutOfRange, NotANumber])), (a -> Str) -> Ops(a)
	int_ops = |from_str, str_prefix, utf8_prefix, render| { from_str, str_prefix, utf8_prefix, render }

	## `T.from_str` of some bytes, rendered, or `Err` for invalid UTF-8 or a
	## rejected string.
	whole : Ops(a), List(U8) -> Try(Str, [NoValue])
	whole = |ops, bytes| match Str.from_utf8(bytes) {
		Ok(s) => match (ops.from_str)(s) {
			Ok(v) => Ok((ops.render)(v))
			Err(_) => Err(NoValue)
		}
		Err(_) => Err(NoValue)
	}

	## The observation the contract requires for a token of `len` bytes whose
	## whole-token value is `parsed`.
	expected_obs : List(U8), U64, Try(Str, [NoValue]) -> Obs
	expected_obs = |bytes, len, parsed|
		if len == 0 {
			NotANumber
		} else {
			match parsed {
				Ok(text) => Parsed(text, bytes.drop_first(len))
				Err(NoValue) => OutOfRange
			}
		}

	## Bound parser work independently of the generator. Encoded example
	## mutations bypass the generator entirely.
	valid : Case -> Bool
	valid = |c| c.raw.len() <= 1024 and c.body.len() <= 1024 and c.tail.len() <= 256 and c.terminator <= 3

	examples : List((Str, Str)) -> List(Fuzz.Example(Case))
	examples = |fixtures| {
		extra = [
			("empty", ""),
			("no number", "x"),
			("missing exponent", "1e+"),
			("trailing separator", "1_"),
			("adjacent separators", "1__2"),
			("explicit positive", "+1"),
			("non-ASCII suffix", "42🦆"),
			("long token", Str.repeat("0", 128).concat("1")),
			("exponent overflow", "1e99999999999999999999999"),
			("valid separator", "1_2,"),
			("trailing point", "1.,"),
			("heap remainder", "7;".concat(Str.repeat("x", 30))),
		]
		named = fixtures.concat(extra).map(
			|(name, text)| Fuzz.example({ name, revision: "1", make: || { body: text.to_utf8(), raw: [], use_raw: Bool.False, tail: "after".to_utf8(), terminator: 0.U8 } }),
		)
		named.append(Fuzz.example({ name: "non-UTF-8 suffix", revision: "1", make: || { body: [], raw: ['1', 255.U8], use_raw: Bool.True, tail: [128], terminator: 1 } }))
	}

	goals : List(Str)
	goals = ["list_result", "str_result", "invalid UTF-8", "out of range", "not a number", "mutant:wrong rest", "mutant:wrong number", "mutant:wrong error", "mutant:copy input", "mutant:reject value", "mutant:stop at separator", "mutant:misplace point"]

	Verdict : [Correct, WrongRest, WrongNumber, WrongError, Allocated]
	judge : Obs, Obs, U64, U64 -> Verdict
	judge = |expected, actual, allocs, requested|
		if allocs != 0 or requested != 0 {
			Allocated
		} else {
			match (expected, actual) {
				(Parsed(want, remaining), Parsed(got, rest)) =>
					if want != got {
						WrongNumber
					} else if remaining != rest {
						WrongRest
					} else {
						Correct
					}
				_ => if (expected == actual) Correct else WrongError
			}
		}

	## Feed corrupted observations to the same validator. Restrict the
	## mutations to features actually exercised on this input.
	controls! : Obs, U64 => {}
	controls! = |actual, len| {
		match actual {
			Parsed(value, rest) => {
				if !rest.is_empty() {
					if judge(actual, Parsed(value, rest.drop_first(1)), 0, 0) != WrongRest {
						crash "consuming an extra byte went undetected"
					}
					Star.mark!("mutant:wrong rest")
				}
				if value != "0" {
					if judge(actual, Parsed("0", rest), 0, 0) != WrongNumber {
						crash "zeroing the parsed value went undetected"
					}
					Star.mark!("mutant:wrong number")
				}
				if judge(actual, OutOfRange, 0, 0) != WrongError {
					crash "rejecting a representable token went undetected"
				}
				Star.mark!("mutant:reject value")
				if len > 23 {
					if judge(actual, actual, 1, len) != Allocated {
						crash "allocating a copy went undetected"
					}
					Star.mark!("mutant:copy input")
				}
			}
			OutOfRange => {
				if judge(actual, NotANumber, 0, 0) != WrongError {
					crash "conflating overflow with syntax went undetected"
				}
				Star.mark!("mutant:wrong error")
				Star.mark!("out of range")
			}
			NotANumber => Star.mark!("not a number")
		}
	}

	## Run both prefix parsers on `bytes` (the `Str` one only when the bytes
	## are valid UTF-8), with no allocation and no leak, and require that they
	## agree with `expected`, with `T.from_str` on the consumed token, and with
	## maximality: no longer prefix (up to 32 bytes past the token) is accepted
	## by `T.from_str`.
	check_bytes! : Str, Ops(a), List(U8), U64, Obs => {}
	check_bytes! = |label, ops, bytes, token_len, expected| {
		{ value: list_result, stats: list_allocs_stats } = Star.measure!("list_result", || (ops.utf8_prefix)(bytes))
		list_allocs = list_allocs_stats.allocs + list_allocs_stats.reallocs
		if OraclePolicy.lss_violated(list_allocs != 0) {
			crash "${label}.from_utf8_prefix allocated ${list_allocs.to_str()} times on ${NumText.show_bytes(bytes)}"
		}
		list_obs = observe_list(list_result, ops.render)
		if judge(expected, list_obs, OraclePolicy.measured_allocations(list_allocs), OraclePolicy.measured_allocations(list_allocs_stats.requested_bytes)) != Correct {
			crash "${label}.from_utf8_prefix(${Str.inspect(bytes)}) = ${show_obs(list_obs)}, expected ${show_obs(expected)}"
		}
		match Str.from_utf8(bytes) {
			Ok(s) => {
				{ value: str_result, stats: str_allocs_stats } = Star.measure!("str_result", || (ops.str_prefix)(s))
				str_allocs = str_allocs_stats.allocs + str_allocs_stats.reallocs
				if OraclePolicy.lss_violated(str_allocs != 0) {
					crash "${label}.from_str_prefix allocated ${str_allocs.to_str()} times on ${Str.inspect(s)}"
				}
				str_obs = observe_str(str_result, ops.render)
				if judge(list_obs, str_obs, OraclePolicy.measured_allocations(str_allocs), OraclePolicy.measured_allocations(str_allocs_stats.requested_bytes)) != Correct {
					crash "${label}.from_str_prefix(${Str.inspect(s)}) = ${show_obs(str_obs)} but from_utf8_prefix = ${show_obs(list_obs)}"
				}
			}
			Err(_) => Star.mark!("invalid UTF-8")
		}
		controls!(list_obs, bytes.len())
		# A separator between digits and a point after them move the token
		# boundary. Integers stop before the point and other types take it.
		match list_obs {
			Parsed(_, _) if bytes == "1_2,".to_utf8() => {
				stopped = whole(ops, "1".to_utf8()) ?? crash "${label}.from_str rejected 1"
				if judge(list_obs, Parsed(stopped, "_2,".to_utf8()), 0, 0) != WrongNumber {
					crash "stopping at a separator went undetected"
				}
				Star.mark!("mutant:stop at separator")
			}
			Parsed(value, rest) if bytes == "1.,".to_utf8() => {
				moved = if (rest.starts_with(['.'])) rest.drop_first(1) else ['.'].concat(rest)
				if judge(list_obs, Parsed(value, moved), 0, 0) != WrongRest {
					crash "misplacing the token boundary at a point went undetected"
				}
				Star.mark!("mutant:misplace point")
			}
			_ => {}
		}
		# Split property and error classification against `T.from_str`.
		token = bytes.take_first(token_len)
		match (list_obs, whole(ops, token)) {
			(Parsed(text, _), Ok(from_str_text)) if text == from_str_text => {}
			(Parsed(text, _), got) => crash "${label}: prefix value ${text} but from_str(${NumText.show_bytes(token)}) = ${Str.inspect(got)}"
			(OutOfRange, Err(NoValue)) => {}
			(OutOfRange, Ok(text)) => crash "${label}: OutOfRange but from_str(${NumText.show_bytes(token)}) = ${text}"
			(NotANumber, _) => {}
		}
		# Maximality.
		limit = if (bytes.len() < token_len + 32) bytes.len() else token_len + 32
		var $k = token_len + 1
		while $k <= limit {
			match whole(ops, bytes.take_first($k)) {
				Ok(text) => crash "${label}: token has ${token_len.to_str()} bytes but from_str accepts the longer prefix ${NumText.show_bytes(bytes.take_first($k))} = ${text}"
				Err(NoValue) => {}
			}
			$k = $k + 1
		}
	}

	## Round trip: when `T.from_str` accepts `body`, `body ++ terminator ++
	## tail` parses as the whole body with the terminator and tail as `rest`.
	check_round_trip! : Str, Ops(a), List(U8), U8, List(U8) => {}
	check_round_trip! = |label, ops, body, terminator_index, tail| match whole(ops, body) {
		Err(NoValue) => {}
		Ok(text) => {
			terminator = NumText.terminators.get(terminator_index.to_u64()) ?? ','
			after = [terminator].concat(tail)
			joined = body.concat(after)
			obs = observe_list((ops.utf8_prefix)(joined), ops.render)
			if obs != Parsed(text, after) {
				crash "${label}: from_str accepts ${NumText.show_bytes(body)} = ${text} but the prefix parse of ${NumText.show_bytes(joined)} is ${show_obs(obs)}"
			}
			match Str.from_utf8(joined) {
				Ok(s) => {
					str_obs = observe_str((ops.str_prefix)(s), ops.render)
					if str_obs != obs {
						crash "${label}: Str and List(U8) prefix parsers disagree on ${Str.inspect(s)}"
					}
				}
				Err(_) => {}
			}
		}
	}

	## Integer family: the reference oracle decides the whole result.
	## `negative_max` is the magnitude of the type's minimum.
	check_int! : Case, Str, U128, U128, Ops(a) => {}
	check_int! = |case, label, positive_max, negative_max, ops| {
		raw = input(case)
		lossy = Str.from_utf8_lossy(raw).to_utf8()
		for bytes in [raw, lossy] {
			token = NumText.int_token(bytes)
			parsed = match NumText.expect_int(token, positive_max, negative_max) {
				Value(text) => Ok(text)
				_ => Err(NoValue)
			}
			check_bytes!(label, ops, bytes, token.len, expected_obs(bytes, token.len, parsed))
		}
		check_round_trip!(label, ops, lossy, case.terminator, case.tail)
	}

	## Check the whole-token result against exact IEEE rounding bounds
	## before comparing both prefix parsers with that result.
	check_float! : Case, Str, FloatOracle.Format, Ops(a), (a -> U64) => {}
	check_float! = |case, label, fmt, ops, bits| {
		raw = input(case)
		lossy = Str.from_utf8_lossy(raw).to_utf8()
		for bytes in [raw, lossy] {
			token = NumText.float_token(bytes)
			token_bytes = bytes.take_first(token.len)
			text = Str.from_utf8(token_bytes) ?? crash "non-ASCII float token"
			parsed = (ops.from_str)(text)
			verdict = FloatOracle.judge(fmt, token_bytes, parsed.map_ok(bits))
			if verdict != Correct {
				crash "${label}: ${Str.inspect(verdict)} for ${Str.inspect(text)}"
			}
			observation = parsed.map_ok(ops.render).map_err(|_| NoValue)
			check_bytes!(label, ops, bytes, token.len, expected_obs(bytes, token.len, observation))
		}
		check_round_trip!(label, ops, lossy, case.terminator, case.tail)
	}

	## Dec: the reference scanner decides the token and the exact scaled
	## value, so `OutOfRange` must mean the token is inexact or out of range.
	## Build the expected Dec directly from its signed attosecond count.
	check_dec! : Case => {}
	check_dec! = |case| {
		ops = dec_ops
		raw = input(case)
		lossy = Str.from_utf8_lossy(raw).to_utf8()
		for bytes in [raw, lossy] {
			token = NumText.dec_token(bytes)
			canonical = match token.value {
				Scaled(negative, m) if dec_fits(negative, m) => {
					attos = if (negative) (0.U128).minus_wrap(m) else m
					Ok(Dec.from_attos(attos.to_i128_wrap()).to_str())
				}
				_ => Err(NoValue)
			}
			token_bytes = bytes.take_first(token.len)
			parsed = whole(ops, token_bytes)
			if token.len > 0 and canonical != parsed {
				crash "Dec: token ${NumText.show_bytes(token_bytes)} has exact value ${Str.inspect(canonical)} but from_str gives ${Str.inspect(parsed)}"
			}
			check_bytes!("Dec", ops, bytes, token.len, expected_obs(bytes, token.len, canonical))
		}
		check_round_trip!("Dec", ops, lossy, case.terminator, case.tail)
	}

	dec_ops : Ops(Dec)
	dec_ops = int_ops(Dec.from_str, Dec.from_str_prefix, Dec.from_utf8_prefix, Dec.to_str)

	## Dec is an I128 scaled by 10^18.
	dec_fits : Bool, U128 -> Bool
	dec_fits = |negative, m| if (negative) m <= 170141183460469231731687303715884105728 else m <= 170141183460469231731687303715884105727
}
