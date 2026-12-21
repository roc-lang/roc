app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import JsonScalar
import WholeNumber

parse : Str -> Try(U64, [InvalidJson(Str)])
parse = |input| Json.parse(input)

target = JsonScalar.suite(
	"jsonToU64",
	[
		("zero", "0"),
		("leading zero", "00"),
		("maximum", "18446744073709551615"),
		("overflow", "18446744073709551616"),
		("negative zero", "-0"),
		("negative", "-1"),
		("plus sign", "+1"),
		("separator", "1_0"),
		("radix", "0x10"),
		("exponent", "1e3"),
		("fraction", "1.0"),
		("surrounding whitespace", "\t 12\r\n"),
		("non-JSON space", "\u(A0)1"),
	],
	[
		("-0", Decoded("0"), AcceptedInvalid, "mutant:accept negative zero"),
		("1_0", Decoded("10"), AcceptedInvalid, "mutant:accept separator"),
		("1e3", Decoded("1000"), AcceptedInvalid, "mutant:accept exponent"),
		("18446744073709551616", Decoded("0"), AcceptedInvalid, "mutant:wrap overflow"),
	],
	WholeNumber.generator,
	JsonScalar.unsigned,
	parse,
	U64.to_str,
	Json.to_str,
	|n| Str.repeat(" ", n).concat("18446744073709551615"),
)
