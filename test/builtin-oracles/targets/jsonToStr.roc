app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import JsonScalar

parse : Str -> Try(Str, [InvalidJson(Str)])
parse = |input| Json.parse(input)

## Build escaped and raw fragments independently of Json.to_str. Invalid
## escape digits, unpaired UTF-16 units and truncated escapes remain inputs.
fragment : U8, U16 -> Str
fragment = |kind, code| {
	alphabet = "0123456789ABCDEF".to_utf8()
	digit = |d| alphabet.get(d.to_u64() % 16) ?? crash "hex digit"
	match kind {
		0 => "\\u".concat(Str.from_utf8_lossy([digit(code // 4096), digit(code // 256), digit(code // 16), digit(code)]))
		1 => "\\".concat(Str.from_utf8_lossy([code.to_u8_wrap()]))
		2 => "\\n"
		3 => "\\\""
		4 => "\\u00"
		_ => Str.from_utf8_lossy([code.to_u8_wrap()])
	}
}

generator : Fuzz.Generator(Str)
generator = Fuzz.map2(
	Fuzz.list(Fuzz.map2(Fuzz.u8_in(0, 9), Fuzz.u16, fragment), 64),
	Fuzz.u8_in(0, 7),
	|body, shape| {
		quoted = "\"".concat(Str.join_with(body, "")).concat("\"")
		match shape {
			0 => quoted.drop_suffix("\"")
			1 => quoted.concat(" x")
			2 => " \t".concat(quoted).concat("\r")
			_ => quoted
		}
	},
)

target = JsonScalar.suite(
	"jsonToStr",
	[
		("replacement character", "\"\\uFFFD\""),
		("expanded controls", "\"".concat(Str.repeat("\\u0001", 256)).concat("\"")),
		("quoted empty", "\"\""),
		("seed string", "\"Roc🦆\""),
		("UTF-8", "\t\"Roc 🦆\"\n"),
		("simple escapes", "\"\\\"\\\\\\/\\b\\f\\n\\r\\t\""),
		("BMP", "\"\\u0000\\u00e9\\u20AC\""),
		("paired surrogates", "\"\\uD800\\uDC00\\uDBFF\\uDFFF\""),
		("high alone", "\"\\uD800\""),
		("low alone", "\"\\uDFFF\""),
		("split pair", "\"\\uD800a\\uDC00\""),
		("invalid hex", "\"\\u12xy\""),
		("unknown escape", "\"\\q\""),
		("raw newline", "\"a\nb\""),
		("unterminated", "\"abc"),
		("truncated escape", "\"\\u00\""),
		("raw tab", "\"a\tb\""),
		("raw delete", "\"\u(7F)\""),
		("escaped final quote", "\"abc\\\""),
	],
	[
		("\"a\tb\"", Decoded("a\tb"), AcceptedInvalid, "mutant:accept raw tab"),
		("\"\u(7F)\"", Invalid, SpuriousRejection, "mutant:reject delete"),
		("\"abc\\\"", Decoded("abc"), AcceptedInvalid, "mutant:end at an escaped quote"),
	],
	generator,
	JsonScalar.string,
	parse,
	|s| s,
	Json.to_str,
	|n| "\"".concat(Str.repeat("\\u0041", n)).concat("\""),
)
