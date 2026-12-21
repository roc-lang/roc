app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
import pf.Bench
import Prefix

## Dec prefix parsing (roc-lang/roc#11705).
##
## The reference scanner in NumText.roc computes the token and its exact
## value scaled by 10^18, so `OutOfRange` must mean the token is inexact
## (more than 18 fractional digits) or outside Dec's range, and every `Ok`
## value must equal the exact value. The split, maximality, Str/List(U8)
## agreement, zero-allocation, round-trip, and leak properties are the same
## as for integers.
test! : Prefix.Case => Fuzz.Outcome
test! = |case| {
	if !Prefix.valid(case) {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| Prefix.check_dec!(case))
	Fuzz.keep
}

property = Fuzz.target_with!({
	examples: Prefix.examples([
		("maximum", "170141183460469231731.687303715884105727,"),
		("minimum", "-170141183460469231731.687303715884105728"),
		("underflow", "1e-19"),
		("exact", "1e-18"),
		("extra zeros", "1.000000000000000000000"),
		("leading point", "-.125x"),
	]),
	name: "numPrefixDec",
	generator: Prefix.case_generator,
	test!,
	show: Prefix.show_case,
}).with_goals(Prefix.goals)

target = Star.suite([
	property,
	Bench.workload({
		name: "decimal prefix",
		cases: [128.U64, 256, 512, 1024, 2048, 4096, 8192],
		setup: |n| Str.repeat("0", n).concat("1.25,tail"),
		run: Dec.from_str_prefix,
		max_growth: Linear,
	}),
])
