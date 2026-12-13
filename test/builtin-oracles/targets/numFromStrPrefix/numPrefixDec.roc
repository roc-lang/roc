app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star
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
	Star.expect_no_leaks!(|| Prefix.check_dec!(case))
	Fuzz.keep
}

target = Fuzz.target_with!({
	examples: [],
	name: "numPrefixDec",
	# Not a top-level alias: nightly-2026-11-27-f79ae91 panics when an app
	# constant re-exports an imported record-builder generator.
	generator: Prefix.case_generator,
	test!,
	show: Prefix.show_case,
})
