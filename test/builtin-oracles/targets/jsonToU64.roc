app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Arbitrary

parse_u64 : Str -> Try(U64, _)
parse_u64 = |input| Json.parse(input)

## Allocation invariants:
## * `Json.parse` stays within a linear budget based on input size.
## * `Json.to_str` on a `U64` allocates at most once. Even though the
##   rendered digits (at most 20 ASCII characters) always fit in a small
##   string, encoding builds through a growable heap buffer before the
##   final copy, so a single allocation is observed even for small values
##   (verified empirically -- fuzzing surfaced this as an actual 1-alloc
##   cost, not 0 as originally assumed).
main! : List(U8) => U8
main! = |data| {
	input = Arbitrary.new(data).arbitrary_list_u8().value |> Str.from_utf8_lossy
	limit = 4 * input.count_utf8_bytes() + 16
	result = Star.expect_allocs_at_most!(limit, || parse_u64(input))

	match result {
		Ok(decoded) => {
			encoded = Star.expect_allocs_at_most!(1, || Json.to_str(decoded))
			redecoded : U64
			redecoded = match Json.parse(encoded) {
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
	name: "jsonToU64",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
