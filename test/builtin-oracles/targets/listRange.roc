app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

## Allocation invariant: materializing a `U8` range into a `List` allocates
## at most once (a single backing buffer sized for the range).
main! : List(U8) => U8
main! = |data| {
	match data {
		[start, end, inclusive, ..] => {
			range = if inclusive % 2 == 0 {
				U8.range_inclusive_to(start, end)
			} else {
				U8.range_exclusive_to(start, end)
			}
			values : List(U8)
			values = Star.expect_allocs_at_most!(
				1,
				|| List.from_iter(range.iter()),
			)
			if (List.is_empty(values)) 0 else 1
		}
		_ => 2
	}
}

target = Fuzz.target_with!({
	examples: [],
	name: "listRange",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
