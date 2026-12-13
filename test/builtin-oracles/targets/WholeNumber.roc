import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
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

	check! : Str, Result, Observation, Star.Stats => {}
	check! = |text, expected, actual, stats| {
		failure = judge(expected, actual, stats.allocs + stats.reallocs, stats.requested_bytes)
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

	whole : Str, List((Str, Str)), List(Str), (Str -> Result), (Str -> Try(a, [BadNumStr])), (a -> Str) -> Target
	whole = |name, fixtures, extra_goals, reference, parse, render| {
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
				check!(text, expected, actual, stats)
				# Repeat on an independent full buffer, with no retained
				# alias of that copy. This includes the inline representation.
				copy = Str.from_utf8_lossy(text.to_utf8().map(|b| b))
				{ value: fresh, stats: cost } = Star.measure!("parse copy", || parse(copy))
				observed = match fresh {
					Ok(v) => Parsed(render(v))
					Err(BadNumStr) => Rejected
				}
				if judge(expected, observed, cost.allocs + cost.reallocs, cost.requested_bytes) != Correct {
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
		}).with_goals(["parse", "parse copy", "parsed", "malformed", "heap digits", "mutant:reject valid", "mutant:zero magnitude", "mutant:wrap overflow", "mutant:ignore suffix", "mutant:temporary buffer"].concat(extra_goals).concat(fixtures.map(|(label, _)| label)))
		Star.suite([
			property,
			Bench.workload({ name: "zero-padded digits", cases: sizes, setup: padded, run: parse, max_growth: Linear }),
		])
	}

	integer : Str, U128, U128, Str, Str, (Str -> Try(a, [BadNumStr])), (a -> Str) -> Target
	integer = |name, positive, negative, above, below, parse, render| {
		minimum = if (negative == 0) "0" else "-${negative.to_str()}"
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
		]
		goals = if (negative == 0) [] else ["mutant:drop sign"]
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
					(s == "+0x7f" and result != Accepted("127")) {
				crash "radix conversion failed known-answer check"
			}
			result
		}
		whole(name, fixtures, goals, model, parse, render)
	}
}
