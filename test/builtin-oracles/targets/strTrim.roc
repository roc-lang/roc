app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Arbitrary

## Allocation invariant: `Str.trim` returns a view sharing the original's
## backing buffer (or a small inline string), so it must not allocate.
main! : List(U8) => U8
main! = |data| {
	{ value: string, state } = Arbitrary.new(data).arbitrary_str()
	{ value: retain, .. } = state.ratio(1, 2)
	tmp = if (retain) string else ""
	trimmed = Star.expect_allocs_at_most!(0, || string.trim())
	if trimmed != string.trim_start().trim_end() {
		crash "trim disagreed with trim_start followed by trim_end"
	}
	tmp.count_utf8_bytes().to_u8_wrap()
}

target = Fuzz.target_with!({
	examples: [],
	name: "strTrim",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
