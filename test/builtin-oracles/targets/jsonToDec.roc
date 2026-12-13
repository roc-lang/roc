app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import JsonScalar
import WholeNumber

parse : Str -> Try(Dec, [InvalidJson(Str)])
parse = |input| Json.parse(input)

target = JsonScalar.suite(
	"jsonToDec",
	[
		("zero", "-0.0"),
		("seed object", "{\"n\":1.5}"),
		("maximum", "170141183460469231731.687303715884105727"),
		("minimum", "-170141183460469231731.687303715884105728"),
		("overflow", "170141183460469231731.687303715884105728"),
		("atto", "1e-18"),
		("inexact", "1e-19"),
		("maximum exponent", "0e9223372036854775807"),
		("exponent overflow", "0e9223372036854775808"),
		("minimum exponent", "1e-9223372036854775808"),
		("fraction and exponent", "\t-12.345E+2\r\n"),
		("leading zero", "01"),
		("missing integer", ".1"),
		("missing fraction", "1."),
		("plus sign", "+1"),
		("separator", "1_0"),
		("dangling exponent", "1e-"),
		("negative fraction", "-0.5"),
		("largest power of ten", "1e20"),
		("power of ten overflow", "1e21"),
	],
	[
		("-0.5", Decoded("500000000000000000"), CorruptValue, "mutant:drop fraction sign"),
		("1e21", Decoded("0"), AcceptedInvalid, "mutant:wrap scaled exponent"),
	],
	WholeNumber.generator,
	JsonScalar.decimal,
	parse,
	|value| value.to_attos().to_str(),
	Json.to_str,
	|n| "0.".concat(Str.repeat("0", n)).concat("1e").concat(n.to_str()),
)
