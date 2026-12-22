import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
import OraclePolicy
import numFromStrPrefix/NumText as NumText

## Whole-string parsing must consume every byte. The reference scanner
## accumulates unsigned magnitudes without using the builtin parsers.
WholeNumber :: {}.{
	Result : [Accepted(Str), Syntax, Range]
	Observation : [Parsed(Str), Rejected]
	Failure : [WrongValue, LostValue, AcceptedJunk, Wrapped, Allocated, Correct]

	## Compose typed numeric fragments and arbitrary trailing bytes. Preserve
	## invalid UTF-8 as replacement characters since the API takes a Str.
	generator : Fuzz.Generator(Str)
	generator = |state| {
		choice = Fuzz.u8_in(0, 7)(state)
		match choice.value {
			0 => Fuzz.map(Fuzz.list(Fuzz.u8, 256), Str.from_utf8_lossy)(choice.state)
			1 => Fuzz.map(Fuzz.u64, U64.to_str)(choice.state)
			2 => Fuzz.map(Fuzz.i64, I64.to_str)(choice.state)
			3 => scientific(choice.state)
			_ => composed(choice.state)
		}
	}

	## Generate complete fractional literals as well as arbitrary syntax.
	## Include exponents near both IEEE subnormal and overflow boundaries.
	scientific : Fuzz.Generator(Str)
	scientific = Fuzz.map2(
		Fuzz.u64,
		Fuzz.u16,
		|n, bits| {
			sign = if (bits % 2 == 0) "" else "-"
			exponent = (bits // 2 % 681).to_i32() - 340
			"${sign}${(n // 100).to_str()}.${(n % 100).to_str()}e${exponent.to_str()}"
		},
	)

	composed : Fuzz.Generator(Str)
	composed = Fuzz.map2(
		Fuzz.list(Fuzz.map2(Fuzz.u8_in(0, 13), Fuzz.u64, NumText.token_piece), 6),
		Fuzz.list(Fuzz.map2(Fuzz.u8_in(0, 19), Fuzz.u64, NumText.piece), 2),
		|body, tail| Str.from_utf8_lossy(body.concat(tail).join()),
	)

	integer_result : Str, U128, U128 -> Result
	integer_result = |text, positive, negative| {
		token = NumText.int_token(text.to_utf8())
		if token.len != text.count_utf8_bytes() {
			return Syntax
		}
		match NumText.expect_int(token, positive, negative) {
			NotANumber => Syntax
			OutOfRange => Range
			Value(value) => Accepted(value)
		}
	}

	## Compare the signed attosecond count directly, without parsing a
	## second decimal string or negating I128.lowest.
	decimal_result : Str -> Result
	decimal_result = |text| {
		token = NumText.dec_token(text.to_utf8())
		if token.len == 0 or token.len != text.count_utf8_bytes() {
			return Syntax
		}
		match token.value {
			Scaled(_, 0) => Accepted("0")
			Scaled(Bool.True, m) if m <= 170141183460469231731687303715884105728 => Accepted("-${m.to_str()}")
			Scaled(Bool.False, m) if m <= 170141183460469231731687303715884105727 => Accepted(m.to_str())
			_ => Range
		}
	}

	## The zero-allocation contract covers both the success and error paths.
	judge : Result, Observation, U64, U64 -> Failure
	judge = |expected, actual, allocs, bytes| {
		if allocs != 0 or bytes != 0 {
			return Allocated
		}
		match (expected, actual) {
			(Accepted(value), Parsed(got)) => if (value == got) Correct else WrongValue
			(Accepted(_), Rejected) => LostValue
			(Syntax, Parsed(_)) => AcceptedJunk
			(Range, Parsed(_)) => Wrapped
			(_, Rejected) => Correct
		}
	}

	## A fault for one named input: the faulty observation and the failure
	## the judge must report for it.
	Witness : (Str, Observation, Failure, Str)

	## Faults distinguished by the examples every whole-number target shares.
	shared_witnesses : List(Witness)
	shared_witnesses = [
		("-", Parsed("0"), AcceptedJunk, "mutant:accept bare sign"),
		("7 ", Parsed("7"), AcceptedJunk, "mutant:trim trailing space"),
		("1_", Parsed("1"), AcceptedJunk, "mutant:accept trailing separator"),
		("_1", Parsed("1"), AcceptedJunk, "mutant:accept leading separator"),
		("--1", Parsed("1"), AcceptedJunk, "mutant:cancel repeated sign"),
		("1e39", Parsed("0"), Wrapped, "mutant:wrap exponent scaling"),
	]

	check! : Str, Result, Observation, Star.Stats, List(Witness) => {}
	check! = |text, expected, actual, stats, witnesses| {
		failure = judge(expected, actual, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs), OraclePolicy.measured_allocations(stats.requested_bytes))
		if failure != Correct {
			crash "parse ${Str.inspect(text)}: ${Str.inspect(failure)}, expected ${Str.inspect(expected)}, got ${Str.inspect(actual)}, allocs ${stats.allocs.to_str()}, bytes ${stats.requested_bytes.to_str()}"
		}

		# Exercise the same checker with one fault per observation. Only a
		# passing original input can witness a specific mutant rejection.
		match expected {
			Accepted(value) => {
				Star.mark!("parsed")
				if judge(expected, Rejected, 0, 0) != LostValue {
					crash "valid number rejected without detection"
				}
				Star.mark!("mutant:reject valid")
				if value != "0" {
					if judge(expected, Parsed("0"), 0, 0) != WrongValue {
						crash "zeroed magnitude went undetected"
					}
					Star.mark!("mutant:zero magnitude")
				}
				if text.starts_with("-") and value.starts_with("-") {
					if judge(expected, Parsed(value.drop_prefix("-")), 0, 0) != WrongValue {
						crash "dropped sign went undetected"
					}
					Star.mark!("mutant:drop sign")
				}
			}
			Range => {
				if judge(expected, Parsed("0"), 0, 0) != Wrapped {
					crash "wrapped overflow went undetected"
				}
				Star.mark!("mutant:wrap overflow")
			}
			Syntax => {
				Star.mark!("malformed")
				if text == "12x" {
					if judge(expected, Parsed("12"), 0, 0) != AcceptedJunk {
						crash "ignored suffix went undetected"
					}
					Star.mark!("mutant:ignore suffix")
				}
			}
		}
		for (input, fault, reason, label) in witnesses {
			if text == input {
				if judge(expected, fault, 0, 0) != reason {
					crash "${label} went undetected for ${Str.inspect(text)}"
				}
				Star.mark!(label)
			}
		}
		if judge(expected, actual, 1, 64) != Allocated {
			crash "allocating a temporary buffer went undetected"
		}
		Star.mark!("mutant:temporary buffer")
	}

	examples : List((Str, Str)) -> List(Fuzz.Example(Str))
	examples = |fixtures| fixtures.map(|(name, text)| Fuzz.example({ name, revision: "1", make: || text }))

	sizes : List(U64)
	sizes = [128, 256, 512, 1024, 2048, 4096, 8192]

	## Force the entire numeric run to be scanned without overflowing.
	padded : U64 -> Str
	padded = |n| Str.repeat("0", n).concat("1")

	whole : Str, List((Str, Str)), List(Str), List(Witness), (Str -> Result), (Str -> Try(a, [BadNumStr])), (a -> Str) -> Target
	whole = |name, fixtures, extra_goals, own_witnesses, reference, parse, render| {
		witnesses = shared_witnesses.concat(own_witnesses)
		property = Fuzz.target_with!({
			name,
			examples: examples(
				fixtures.concat([
					("empty", ""),
					("zero", "-0"),
					("missing exponent", "1e-"),
					("separator", "1_2"),
					("adjacent separators", "1__2"),
					("trailing junk", "12x"),
					("leading space", " 7"),
					("trailing space", "7 "),
					("bare sign", "-"),
					("bare plus", "+"),
					("trailing separator", "1_"),
					("leading separator", "_1"),
					("repeated sign", "--1"),
					("exponent overflow", "1e39"),
					("Unicode digit", "１"),
					("long zero run", padded(256)),
				]),
			),
			generator,
			test!: |text| {
				if text.count_utf8_bytes() > 1024 {
					return Fuzz.reject
				}
				expected = reference(text)
				# Use a slice of a retained heap string and observe the backing
				# string after parsing to catch writes through a shared view.
				backing = "padding for the number: ".concat(text)
				view = backing.drop_prefix("padding for the number: ")
				{ value, stats } = Star.measure!("parse", || parse(view))
				if backing != "padding for the number: ".concat(text) {
					crash "parser modified shared input"
				}
				actual = match value {
					Ok(v) => Parsed(render(v))
					Err(BadNumStr) => Rejected
				}
				check!(text, expected, actual, stats, witnesses)
				# Repeat on an independent full buffer, with no retained
				# alias of that copy. This includes the inline representation.
				copy = Str.from_utf8_lossy(text.to_utf8().map(|b| b))
				{ value: fresh, stats: cost } = Star.measure!("parse copy", || parse(copy))
				observed = match fresh {
					Ok(v) => Parsed(render(v))
					Err(BadNumStr) => Rejected
				}
				if judge(expected, observed, OraclePolicy.measured_allocations(cost.allocs + cost.reallocs), OraclePolicy.measured_allocations(cost.requested_bytes)) != Correct {
					crash "fresh buffer: expected ${Str.inspect(expected)}, got ${Str.inspect(observed)}"
				}
				if text == padded(256) {
					Star.mark!("heap digits")
				}
				# The shared examples below include both extrema and the
				# adjacent rejected values for every width.
				for (label, literal) in fixtures {
					if text == literal {
						Star.mark!(label)
					}
				}
				Fuzz.keep
			},
			show: Str.inspect,
		}).with_goals(["parse", "parse copy", "parsed", "malformed", "heap digits", "mutant:reject valid", "mutant:zero magnitude", "mutant:wrap overflow", "mutant:ignore suffix", "mutant:temporary buffer"].concat(extra_goals).concat(witnesses.map(|(_, _, _, label)| label)).concat(fixtures.map(|(label, _)| label)))
		Star.suite([
			property,
			Bench.workload({ name: "zero-padded digits", cases: sizes, setup: padded, run: parse, max_growth: Linear }),
		])
	}

	## Lowercase hexadecimal digits of a magnitude, without a prefix.
	hex : U128 -> Str
	hex = |n| {
		alphabet = "0123456789abcdef".to_utf8()
		var $v = n
		var $digits = []
		while $v > 0 {
			$digits = $digits.prepend(alphabet.get(($v % 16).to_u64_wrap()) ?? '0')
			$v = $v // 16
		}
		if ($digits.is_empty()) "0" else Str.from_utf8_lossy($digits)
	}

	integer : Str, U128, U128, Str, Str, (Str -> Try(a, [BadNumStr])), (a -> Str) -> Target
	integer = |name, positive, negative, above, below, parse, render| {
		minimum = if (negative == 0) "0" else "-${negative.to_str()}"
		# Radix literals cross the same edges as decimal ones. U128 has no
		# successor of its maximum, so spell 2^128 directly.
		hex_maximum = "0x${hex(positive)}"
		hex_above = if (positive == U128.highest) "0x1${Str.repeat("0", 32)}" else "0x${hex(positive + 1)}"
		hex_minimum = "-0x${hex(negative)}"
		hex_below = "-0x${hex(negative + 1)}"
		# A wrapping accumulator turns the successor of the maximum into the
		# minimum of a signed width and into zero of an unsigned one.
		wrapped = if (negative == 0) "0" else minimum
		fixtures = [
			("maximum", positive.to_str()),
			("minimum", minimum),
			("one above maximum", above),
			("one below minimum", below),
			("binary", "0B101_01"),
			("negative one", "-1"),
			("hex", "+0x7f"),
			("octal", "0o77"),
			("invalid base digit", "0b102"),
			("point", "1.0"),
			("power", "1e+2"),
			("negative exponent", "2e-1"),
			("huge zero exponent", "0e999999999999999999999"),
			("hex maximum", hex_maximum),
			("hex above maximum", hex_above),
			("hex minimum", hex_minimum),
			("hex below minimum", hex_below),
			("bare prefix", "0x"),
			("separator after prefix", "0x_1"),
			("uppercase hex", "0X7F"),
			("uppercase exponent", "3E1"),
			("exact negative exponent", "20e-1"),
			("leading zero", "010"),
			("invalid octal digit", "0o19"),
		]
		goals = if (negative == 0) [] else ["mutant:drop sign"]
		witnesses = [
			(hex_above, Parsed(wrapped), Wrapped, "mutant:wrap radix overflow"),
			(hex_minimum, Rejected, LostValue, "mutant:reject negative radix"),
			("0x", Parsed("0"), AcceptedJunk, "mutant:accept bare prefix"),
			("0x_1", Parsed("1"), AcceptedJunk, "mutant:separator after prefix"),
			("0X7F", Rejected, LostValue, "mutant:reject uppercase radix"),
			("3E1", Rejected, LostValue, "mutant:reject uppercase exponent"),
			("20e-1", Parsed("2"), Wrapped, "mutant:accept exact negative exponent"),
			("010", Parsed("8"), WrongValue, "mutant:leading zero as octal"),
			("0o19", Parsed("17"), AcceptedJunk, "mutant:octal digit nine"),
		]
		model = |s| {
			result = integer_result(s, positive, negative)
			# Guard the model at both edges independently of accumulation.
			if s == positive.to_str() and result != Accepted(s) {
				crash "reference model rejected the maximum"
			}
			if s == minimum and result != Accepted(s) {
				crash "reference model rejected the minimum"
			}
			if (s == above or s == below) and result != Range {
				crash "reference model accepted a value outside the width"
			}
			if (s == "0B101_01" and result != Accepted("21")) or
				(s == "0o77" and result != Accepted("63")) or
					(s == "+0x7f" and result != Accepted("127")) or
						(s == "0X7F" and result != Accepted("127")) or
							(s == "3E1" and result != Accepted("30")) or
								(s == "010" and result != Accepted("10")) {
				crash "radix conversion failed known-answer check"
			}
			if (s == hex_maximum and result != Accepted(positive.to_str())) or
				(s == hex_minimum and result != Accepted(minimum)) or
					((s == hex_above or s == hex_below) and result != Range) {
				crash "reference model misplaced a radix edge"
			}
			result
		}
		whole(name, fixtures, goals, witnesses, model, parse, render)
	}
}
