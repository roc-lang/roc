app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Arbitrary

## Allocation invariant: `Str.is_empty` must not allocate.
main! : List(U8) => U8
main! = |data| {
	first = Arbitrary.new(data)
	{ value: string, state } = first.arbitrary_str()
	{ value: retain, .. } = state.ratio(1, 2)
	tmp = if (retain) string else ""
	is_empty = Star.expect_allocs_at_most!(0, || string.is_empty())
	if is_empty != (string.count_utf8_bytes() == 0) {
		crash "string emptiness disagreed with its byte length"
	}
	tmp.count_utf8_bytes().to_u8_wrap()
}

target = Fuzz.target_with!({
	examples: [],
	name: "strIsEmpty",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
