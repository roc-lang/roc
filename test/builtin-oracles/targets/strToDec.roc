app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import WholeNumber

target = WholeNumber.whole(
	"strToDec",
	[
		("maximum", "170141183460469231731.687303715884105727"),
		("minimum", "-170141183460469231731.687303715884105728"),
		("one atto above maximum", "170141183460469231731.687303715884105728"),
		("one atto below minimum", "-170141183460469231731.687303715884105729"),
		("atto", "1e-18"),
		("seed fraction", "-123.450"),
		("inexact", "1e-19"),
		("exact with trailing zeros", "1.0000000000000000000000"),
		("fraction", "-.125"),
		("point", "1."),
		("zero exponent overflow", "0e999999999999999999999"),
		("power", "+1_2.5E+2"),
		("misplaced separator", "1_.2"),
	],
	["mutant:drop sign"],
	|text| {
		result = WholeNumber.decimal_result(text)
		if (text == "1e-18" and result != Accepted("1")) or
			(text == "-123.450" and result != Accepted("-123450000000000000000")) or
				(text == "1e-19" and result != Range) {
			crash "decimal model failed known-answer check"
		}
		result
	},
	Dec.from_str,
	|value| value.to_attos().to_str(),
)
