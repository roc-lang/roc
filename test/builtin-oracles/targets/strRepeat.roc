app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

import pf.Arbitrary

## Allocation invariant: `Str.repeat` allocates at most once (a single
## backing buffer sized for the whole repeated string), and repeating zero
## times must allocate nothing at all.
main! : List(U8) => U8
main! = |data| {
	first = Arbitrary.new(data)
	{ value: string, state: choice } = first.arbitrary_str()
	{ value: retain, state: count_input } = choice.ratio(1, 2)
	{ value: count, .. } = count_input.u64_in_inclusive_range(0, 512)
	tmp = if (retain) string else ""

	out = if count == 0 {
		before = Star.alloc_count!()
		zero_out = string.repeat(count)
		after = Star.alloc_count!()
		if after != before {
			crash "Str.repeat(_, 0) allocated ${(after - before).to_str()} times (expected 0)"
		}
		zero_out
	} else {
		Star.expect_allocs_at_most!(
			1,
			|| string.repeat(count),
		)
	}

	if count == 0 and out != "" {
		crash "repeating a string zero times was not empty"
	}
	tmp.count_utf8_bytes().to_u8_wrap()
}

target = Fuzz.target_with!({
	examples: [],
	name: "strRepeat",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
