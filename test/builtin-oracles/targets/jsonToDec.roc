app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Arbitrary

parse_dec : Str -> Try(Dec, _)
parse_dec = |input| Json.parse(input)

## Allocation invariant: parsing stays within a linear budget based on input
## size. (`Dec` can render up to ~40 ASCII characters, so unlike the U64
## target we cannot assume `Json.to_str` stays inline.)
main! : List(U8) => U8
main! = |data| {
	input = Arbitrary.new(data).arbitrary_list_u8().value |> Str.from_utf8_lossy
	limit = 4 * input.count_utf8_bytes() + 16
	result = Star.expect_allocs_at_most!(limit, || parse_dec(input))

	match result {
		Ok(decoded) => {
			redecoded : Dec
			redecoded = match Json.parse(Json.to_str(decoded)) {
				Ok(value) => value
				Err(_) => {
					crash "could not decode JSON after encoding it"
				}
			}
			if decoded != redecoded {
				crash "JSON value changed during round trip"
			}
			0
		}
		Err(_) => 1
	}
}

target = Fuzz.target_with!({
	examples: [],
	name: "jsonToDec",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
