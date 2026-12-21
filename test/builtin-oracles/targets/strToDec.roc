app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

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
		("nineteenth fractional digit", "0.0000000000000000001"),
		("half an atto", "0.0000000000000000005"),
		("largest power of ten", "1e20"),
		("power of ten overflow", "1e21"),
		("hexadecimal", "0x10"),
		("infinity", "inf"),
	],
	["mutant:drop sign"],
	[
		("0.0000000000000000001", Parsed("0"), Wrapped, "mutant:truncate excess digits"),
		("0.0000000000000000005", Parsed("1"), Wrapped, "mutant:round excess digits"),
		("1e21", Parsed("0"), Wrapped, "mutant:wrap scaled exponent"),
		("0x10", Parsed("16000000000000000000"), AcceptedJunk, "mutant:accept hexadecimal"),
		("inf", Parsed("170141183460469231731687303715884105727"), AcceptedJunk, "mutant:saturate infinity"),
	],
	|text| {
		result = WholeNumber.decimal_result(text)
		if (text == "1e-18" and result != Accepted("1")) or
			(text == "-123.450" and result != Accepted("-123450000000000000000")) or
				(text == "1e-19" and result != Range) or
					(text == "1e20" and result != Accepted("100000000000000000000000000000000000000")) or
						(text == "1e21" and result != Range) {
			crash "decimal model failed known-answer check"
		}
		result
	},
	Dec.from_str,
	|value| value.to_attos().to_str(),
)
