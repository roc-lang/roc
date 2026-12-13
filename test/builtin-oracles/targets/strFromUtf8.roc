app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Arbitrary

## Allocation invariant: `Str.from_utf8` allocates at most once (it either
## reuses the input `List(U8)`'s backing buffer or copies into a new one;
## small results are stored inline and allocate nothing).
main! : List(U8) => U8
main! = |data| {
	bytes = Arbitrary.new(data).arbitrary_list_u8().value
	string = match Star.expect_allocs_at_most!(1, || Str.from_utf8(bytes)) {
		Ok(value) => value
		Err(BadUtf8({ index, .. })) => {
			prefix = List.take_first(bytes, index)
			match Str.from_utf8(prefix) {
				Ok(value) => value
				Err(_) => {
					crash "prefix before invalid UTF-8 byte was not valid"
				}
			}
		}
	}

	if Str.to_utf8(string) != List.take_first(bytes, Str.count_utf8_bytes(string)) {
		crash "bytes changed while round-tripping through Str"
	}

	0
}

target = Fuzz.target_with!({
	examples: [],
	name: "strFromUtf8",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
