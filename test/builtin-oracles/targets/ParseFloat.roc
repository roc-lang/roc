import pf.Bench
import pf.Fuzz
import pf.Star
import pf.Target
import OraclePolicy
import WholeNumber
import numFromStrPrefix/FloatOracle as FloatOracle

ParseFloat :: {}.{
	suite : Str, FloatOracle.Format, (Str -> Try(a, [BadNumStr])), (a -> U64), List((Str, Str, Try(U64, [BadNumStr]))) -> Target
	suite = |name, fmt, parse, bits, fixtures| {
		# The decimal exponent exceeds both formats' largest, but the value
		# is 1e38, which both represent.
		unnormalized = "0.${Str.repeat("0", 299)}1e338"
		one = fmt.bias.to_u64_wrap() * fmt.hidden
		# Faulty results that the shared examples distinguish, and the
		# failure the oracle must report for each.
		witnesses = [
			("-inf", Err(BadNumStr), WrongSpecial, "mutant:reject short infinity"),
			("infinite", Ok(fmt.infinity), Syntax, "mutant:accept infinity prefix"),
			(".", Ok(0), Syntax, "mutant:accept bare point"),
			("0e999999999999999999999", Err(BadNumStr), RejectedFinite, "mutant:overflow a zero"),
			# 10.0 is the result when the exponent wraps to 1.
			("1e4294967297", Ok(one + 3 * fmt.hidden + fmt.hidden // 4), WrongRounding, "mutant:wrap exponent"),
			(unnormalized, Err(BadNumStr), RejectedFinite, "mutant:limit the literal exponent"),
		]
		property = Fuzz.target_with!({
			name,
			generator: WholeNumber.generator,
			examples: WholeNumber.examples(
				fixtures.map(|(label, s, _)| (label, s)).concat([
					("empty", ""),
					("negative zero", "-0.0"),
					("case-folded infinity", "-iNfInItY"),
					("case-folded NaN", "+nAn"),
					("positive decimal", "1.25"),
					("leading point", "-.25"),
					("underscores", "1_2.3_4e-0_1"),
					("invalid separator", "2_.0"),
					("invalid exponent", "2E+"),
					("invalid suffix", "1.25x"),
					("hexadecimal", "0x1.8p+3"),
					("hexadecimal without exponent", "0x1.1"),
					("negative underflow", "-1e-5000"),
					("short infinity", "-inf"),
					("word after infinity", "infinite"),
					("bare point", "."),
					("zero with a huge exponent", "0e999999999999999999999"),
					("exponent past 32 bits", "1e4294967297"),
					("unnormalized exponent", unnormalized),
					("long decimal", WholeNumber.padded(256)),
				]),
			),
			test!: |text| {
				if text.count_utf8_bytes() > 1024 {
					return Fuzz.reject
				}
				snapshot = text.to_utf8().map(|b| b)
				{ value, stats } = Star.measure!("parse", || parse(text))
				if OraclePolicy.lss_violated(stats.allocs + stats.reallocs != 0 or stats.requested_bytes != 0) {
					crash "float parser allocated a temporary buffer"
				}
				if text.to_utf8() != snapshot {
					crash "float parser modified its input"
				}
				observed = value.map_ok(bits)
				copy = Str.from_utf8(snapshot.map(|b| b)) ?? crash "snapshot is not UTF-8"
				duplicate = Star.measure!("parse copy", || parse(copy))
				if duplicate.value.map_ok(bits) != observed or OraclePolicy.lss_violated(duplicate.stats.allocs + duplicate.stats.reallocs != 0 or duplicate.stats.requested_bytes != 0) {
					crash "${name} changed result or allocated on a fresh input"
				}
				verdict = FloatOracle.judge(fmt, snapshot, observed)
				if verdict != Correct {
					crash "${name}(${Str.inspect(text)}): ${Str.inspect(verdict)}, got ${Str.inspect(observed)}"
				}

				# Pin the interval model to independently computed IEEE bits.
				for (label, s, expected) in fixtures {
					if s == text {
						if observed != expected {
							crash "wrong IEEE bits for ${label}: expected ${Str.inspect(expected)}, got ${Str.inspect(observed)}"
						}
						Star.mark!(label)
					}
				}
				for (input, fault, failure, label) in witnesses {
					if text == input {
						if FloatOracle.judge(fmt, snapshot, fault) != failure {
							crash "${label} went undetected for ${Str.inspect(text)}"
						}
						Star.mark!(label)
					}
				}
				# The negative zero witness distinguishes signs even
				# though the values compare equal as floats.
				match observed {
					Ok(v) if v == fmt.sign => {
						if FloatOracle.judge(fmt, snapshot, Ok(0)) != WrongSign {
							crash "negative zero lost its sign undetected"
						}
						Star.mark!("mutant:lost zero sign")
					}
					Ok(v) if v > 0 and v < fmt.infinity => {
						if FloatOracle.judge(fmt, snapshot, Ok(v.bitwise_xor(1))) != WrongRounding {
							crash "one-ULP error went undetected"
						}
						Star.mark!("mutant:one ulp")
					}
					Err(BadNumStr) if text == "1.25x" => {
						if FloatOracle.judge(fmt, snapshot, Ok(fmt.bias.to_u64_wrap() * fmt.hidden + fmt.hidden // 4)) != Syntax {
							crash "parser accepting trailing junk went undetected"
						}
						Star.mark!("mutant:ignore suffix")
					}
					Err(BadNumStr) if text.starts_with("1e+") and text.count_utf8_bytes() > 3 and text.to_utf8().drop_first(3).all(|b| b >= '0' and b <= '9') => {
						if FloatOracle.judge(fmt, snapshot, Ok(fmt.infinity)) != Overflow {
							crash "finite syntax returning infinity went undetected"
						}
						Star.mark!("mutant:overflow to infinity")
					}
					Ok(v) if v == fmt.infinity + fmt.hidden // 2 => Star.mark!("nan")
					_ => {}
				}
				Fuzz.keep
			},
			show: Str.inspect,
		}).with_goals(["parse", "parse copy", "nan", "mutant:lost zero sign", "mutant:one ulp", "mutant:ignore suffix", "mutant:overflow to infinity"].concat(witnesses.map(|(_, _, _, label)| label)).concat(fixtures.map(|(label, _, _)| label)))
		Star.suite([
			property,
			Bench.workload({ name: "zero-padded float", cases: WholeNumber.sizes, setup: WholeNumber.padded, run: parse, max_growth: Linear }),
		])
	}
}
