import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
import OraclePolicy
import numFromStrPrefix/JsonGrammar as JsonGrammar
import numFromStrPrefix/NumText as NumText
import WholeNumber

JsonScalar :: {}.{
	Result : [Decoded(Str), Invalid]
	Failure : [CorruptValue, SpuriousRejection, AcceptedInvalid, TooManyAllocs, ExcessBytes, Correct]

	unsigned : Str -> Result
	unsigned = |text| {
		bytes = JsonGrammar.core(text.to_utf8())
		if !JsonGrammar.is_json_literal(bytes, UnsignedInt) {
			return Invalid
		}
		match NumText.accumulate(bytes, 0, bytes.len(), 10) {
			Ok(value) if value <= 18446744073709551615 => Decoded(value.to_str())
			_ => Invalid
		}
	}

	decimal : Str -> Result
	decimal = |text| {
		bytes = JsonGrammar.core(text.to_utf8())
		if !JsonGrammar.is_json_literal(bytes, Number) {
			return Invalid
		}
		# Json's exponent is a signed I64, even for a zero coefficient.
		match bytes.find_first_index(|c| c == 'e' or c == 'E') {
			Ok(index) => match WholeNumber.integer_result(Str.from_utf8_lossy(bytes.drop_first(index + 1)), 9223372036854775807, 9223372036854775808) {
				Accepted(_) => {}
				_ => return Invalid
			}
			Err(_) => {}
		}
		match WholeNumber.decimal_result(Str.from_utf8_lossy(bytes)) {
			Accepted(value) => Decoded(value)
			_ => Invalid
		}
	}

	## Parse the sequence of consecutive unicode escapes as little-endian
	## UTF-16. This lets the independent UTF-16 decoder reject unpaired
	## surrogates, including a pair separated by a literal or simple escape.
	string : Str -> Result
	string = |text| {
		bytes = JsonGrammar.core(text.to_utf8())
		n = bytes.len()
		if n < 2 or NumText.at(bytes, 0) != '"' or NumText.at(bytes, n - 1) != '"' {
			return Invalid
		}
		var $i = 1.U64
		var $out = []
		while $i < n - 1 {
			c = NumText.at(bytes, $i)
			if c == '"' or c < 32 {
				return Invalid
			}
			if c != '\\' {
				$out = $out.append(c)
				$i = $i + 1
			} else if NumText.at(bytes, $i + 1) == 'u' {
				var $units = []
				while NumText.at(bytes, $i) == '\\' and NumText.at(bytes, $i + 1) == 'u' {
					if $i + 6 > n - 1 {
						return Invalid
					}
					var $unit = 0.U64
					for offset in (2.U64).until(6) {
						digit = NumText.digit_value(NumText.at(bytes, $i + offset))
						if digit >= 16 {
							return Invalid
						}
						$unit = $unit * 16 + digit
					}
					$units = $units.append($unit.to_u8_wrap()).append(($unit // 256).to_u8_wrap())
					$i = $i + 6
				}
				match Str.from_utf16_le($units) {
					Ok(s) => {
						$out = $out.concat(s.to_utf8())
					}
					Err(_) => return Invalid
				}
			} else {
				if $i + 2 > n - 1 {
					return Invalid
				}
				escaped = NumText.at(bytes, $i + 1)
				decoded = match escaped {
					'"' | '\\' | '/' => escaped
					'b' => 8
					'f' => 12
					'n' => 10
					'r' => 13
					't' => 9
					_ => return Invalid
				}
				$out = $out.append(decoded)
				$i = $i + 2
			}
		}
		match Str.from_utf8($out) {
			Ok(value) => Decoded(value)
			Err(_) => crash "reference decoder constructed invalid UTF-8"
		}
	}

	## Bound allocation calls (including reallocs) and total byte traffic.
	judge : Result, Result, U64, U64, U64 -> Failure
	judge = |expected, actual, len, allocs, requested| {
		if allocs > len + 16 {
			return TooManyAllocs
		}
		if requested > 16 * len + 512 {
			return ExcessBytes
		}
		match (expected, actual) {
			(Decoded(s), Decoded(t)) => if (s == t) Correct else CorruptValue
			(Decoded(_), Invalid) => SpuriousRejection
			(Invalid, Decoded(_)) => AcceptedInvalid
			(Invalid, Invalid) => Correct
		}
	}

	## A byte cut through the last scalar can decode as U+FFFD, which
	## is unchanged when the input already ends with a replacement character.
	drop_scalar : Str -> Str
	drop_scalar = |s| {
		for width in (1.U64).until(5) {
			match s.drop_last_bytes(width) {
				Ok(prefix) => return prefix
				Err(BadUtf8) => {}
			}
		}
		crash "final scalar wider than four bytes"
	}

	## A fault for one named input: the faulty result and the failure the
	## judge must report for it.
	Witness : (Str, Result, Failure, Str)

	pad_to : Str, U64 -> Str
	pad_to = |s, target_len| {
		len = s.count_utf8_bytes()
		if len < target_len {
			Str.repeat(" ", target_len - len).concat(s)
		} else {
			s
		}
	}

	suite : Str, List((Str, Str)), List(Witness), Fuzz.Generator(Str), (Str -> Result), (Str -> Try(a, [InvalidJson(Str)])), (a -> Str), (a -> Str), (U64 -> Str) -> Target
	suite = |name, fixtures, own_witnesses, generator, reference, parse, render, encode, setup| {
		# A form feed is whitespace to many trimming routines but not to JSON.
		form_feed = "\u(0C)".concat(setup(0))
		witnesses = own_witnesses.append((form_feed, reference(setup(0)), AcceptedInvalid, "mutant:non-JSON whitespace"))
		property = Fuzz.target_with!({
			name,
			generator,
			examples: WholeNumber.examples(
				fixtures.concat([
					("empty", ""),
					("wrong type", "null"),
					("inline boundary 23B", pad_to(setup(0), 23)),
					("heap boundary 24B", pad_to(setup(0), 24)),
					("long valid", setup(256)),
					("trailing data", setup(16).concat(" x")),
					("form feed", form_feed),
				]),
			),
			test!: |input| {
				n = input.count_utf8_bytes()
				if n > 2048 {
					return Fuzz.reject
				}
				snapshot = input.to_utf8().map(|b| b)
				expected = reference(input)
				{ value, stats } = Star.measure!("decode", || parse(input))
				if input.to_utf8() != snapshot {
					crash "JSON parser changed its input"
				}
				actual = match value {
					Ok(v) => Decoded(render(v))
					Err(InvalidJson(_)) => Invalid
				}
				failure = judge(expected, actual, n, OraclePolicy.measured_allocations(stats.allocs + stats.reallocs), OraclePolicy.measured_allocations(stats.requested_bytes))
				if failure != Correct {
					crash "${name}(${Str.inspect(input)}): ${Str.inspect(failure)}, expected ${Str.inspect(expected)}, got ${Str.inspect(actual)}"
				}

				# Sliced and spare-capacity backing storage must decode identically.
				slice_owner = "pad:${input}!"
				slice_snap = slice_owner.to_utf8()
				sliced = (slice_owner.drop_first_bytes(4) ?? crash "slice front").drop_last_bytes(1) ?? crash "slice back"
				slice_res = Star.measure!("decode slice", || parse(sliced))
				slice_actual = match slice_res.value {
					Ok(v) => Decoded(render(v))
					Err(InvalidJson(_)) => Invalid
				}
				if judge(expected, slice_actual, n, OraclePolicy.measured_allocations(slice_res.stats.allocs + slice_res.stats.reallocs), OraclePolicy.measured_allocations(slice_res.stats.requested_bytes)) != Correct or slice_owner.to_utf8() != slice_snap {
					crash "${name} slice(${Str.inspect(input)}) failed or mutated owner"
				}
				spare = Str.with_capacity(n + 32).concat(input)
				spare_res = Star.measure!("decode spare", || parse(spare))
				spare_actual = match spare_res.value {
					Ok(v) => Decoded(render(v))
					Err(InvalidJson(_)) => Invalid
				}
				if judge(expected, spare_actual, n, OraclePolicy.measured_allocations(spare_res.stats.allocs + spare_res.stats.reallocs), OraclePolicy.measured_allocations(spare_res.stats.requested_bytes)) != Correct {
					crash "${name} spare(${Str.inspect(input)}) failed"
				}

				for (text, fault, reason, label) in witnesses {
					if input == text {
						if judge(expected, fault, n, 0, 0) != reason {
							crash "${label} went undetected for ${Str.inspect(input)}"
						}
						Star.mark!(label)
					}
				}
				match value {
					Ok(decoded) => {
						{ value: encoded, stats: cost } = Star.measure!("encode", || encode(decoded))
						# The builder starts with room for inline numbers. A Dec
						# can also require a heap string. Escaping a string expands
						# each control byte to at most six ASCII bytes.
						if OraclePolicy.lss_violated(cost.allocs > 4 or cost.requested_bytes > 16 * encoded.count_utf8_bytes() + 256) {
							crash "JSON encoding exceeded its output budget"
						}
						if OraclePolicy.lss_violated(name == "jsonToU64" and cost.allocs + cost.reallocs > 1) {
							crash "U64 JSON encoding used more than one allocation"
						}
						if reference(encoded) != expected or parse(encoded).map_ok(render) != Ok(render(decoded)) {
							crash "JSON value changed during round trip"
						}
						if judge(expected, Invalid, n, 0, 0) != SpuriousRejection {
							crash "rejection of valid JSON went undetected"
						}
						Star.mark!("mutant:reject valid")
						s = render(decoded)
						if !s.is_empty() {
							short = drop_scalar(s)
							if judge(expected, Decoded(short), n, 0, 0) != CorruptValue {
								crash "truncated value went undetected"
							}
							Star.mark!("mutant:truncate value")
						}
						if n >= 64 {
							# Copying the entire input once per byte exceeds
							# the linear ceiling on a long document.
							if judge(expected, actual, n, n, n * n) != ExcessBytes {
								crash "quadratic copying went undetected"
							}
							Star.mark!("mutant:quadratic copies")
						}
					}
					Err(_) => {
						if input.ends_with(" x") and reference(input.drop_suffix(" x")) != Invalid {
							prefix = input.drop_suffix(" x")
							if judge(expected, reference(prefix), n, 0, 0) != AcceptedInvalid {
								crash "accepting a document with trailing junk went undetected"
							}
							Star.mark!("mutant:ignore trailing data")
						}
						Star.mark!("invalid")
					}
				}
				Fuzz.keep
			},
			show: Str.inspect,
		}).with_goals(["decode", "encode", "invalid", "mutant:reject valid", "mutant:truncate value", "mutant:ignore trailing data", "mutant:quadratic copies"].concat(witnesses.map(|(_, _, _, label)| label)))
		Star.suite([
			property,
			Bench.workload({ name: "decode JSON scalar", cases: WholeNumber.sizes, setup, run: parse, max_growth: Linear }),
		])
	}
}
