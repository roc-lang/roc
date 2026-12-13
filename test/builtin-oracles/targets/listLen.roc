app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Arbitrary

## Allocation invariant: `List.len` must not allocate.
main! : List(U8) => U8
main! = |data| {
	list = Arbitrary.new(data).arbitrary_list_u8().value
	len = Star.expect_allocs_at_most!(0, || list.len())
	len.to_u8_wrap()
}

target = Fuzz.target_with!({
	examples: [],
	name: "listLen",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
