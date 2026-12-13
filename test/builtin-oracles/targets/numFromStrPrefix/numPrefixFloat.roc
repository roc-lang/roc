app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import Prefix
import FloatOracle

## Float prefix parsing (roc-lang/roc#11705) for F32 and F64.
##
## The token length comes from the reference scanner in NumText.roc (decimal
## and hex mantissas, exponents, `inf`/`infinity`/`nan` in any case). Values
## are compared bit for bit with `T.from_str` of the token; `OutOfRange` is
## allowed only for a token whose magnitude can overflow the type, and only
## the special words may parse to a non-finite value. The split, maximality,
## Str/List(U8) agreement, zero-allocation, round-trip, and leak properties
## are the same as for integers.
## Bit comparisons include signed zeros. Roc canonicalizes NaNs.
f32_bits : F32 -> Str
f32_bits = |v| v.to_bits().to_str()

f64_bits : F64 -> Str
f64_bits = |v| v.to_bits().to_str()

check! : Prefix.Case => {}
check! = |case| {
	Prefix.check_float!(case, "F32", FloatOracle.f32, Prefix.int_ops(F32.from_str, F32.from_str_prefix, F32.from_utf8_prefix, f32_bits), |v| v.to_bits().to_u64())
	Prefix.check_float!(case, "F64", FloatOracle.f64, Prefix.int_ops(F64.from_str, F64.from_str_prefix, F64.from_utf8_prefix, f64_bits), F64.to_bits)
}

test! : Prefix.Case => Fuzz.Outcome
test! = |case| {
	if !Prefix.valid(case) {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| check!(case))
	Fuzz.keep
}

property = Fuzz.target_with!({
	examples: Prefix.examples([
		("hex", "0x1.8p+3,"),
		("hex missing exponent", "0x1.8p-"),
		("max finite", "1.7976931348623157e308"),
		("F32 subnormal", "1e-45"),
		("F64 subnormal", "5e-324"),
		("NaN", "nAn]"),
		("infinity", "-InFinItY."),
		("negative zero", "-0"),
		("tie", "9007199254740993!"),
	]),
	name: "numPrefixFloat",
	generator: Prefix.case_generator,
	test!,
	show: Prefix.show_case,
}).with_goals(Prefix.goals)

target = Star.suite([
	property,
	Bench.workload({
		name: "float prefix",
		cases: [128.U64, 256, 512, 1024, 2048, 4096, 8192],
		setup: |n| Str.repeat("0", n).concat("1.25,tail"),
		run: F64.from_str_prefix,
		max_growth: Linear,
	}),
])
