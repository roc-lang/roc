app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

## Building a Set from bytes may grow both Dict backing lists. Keep that work
## within a linear budget while checking the resulting contents independently.
main! : List(U8) => U8
main! = |data| {
	Star.expect_no_leaks!(
		|| {
			limit = 40 * List.len(data) + 128
			set = Star.expect_allocs_at_most!(
				limit,
				|| List.fold(data, Set.empty(), Set.insert),
			)
			for element in data {
				if !Set.contains(set, element) {
					crash "set did not contain an inserted element"
				}
			}

			empty = List.fold(data, set, Set.remove)
			if !Set.is_empty(empty) {
				crash "set did not remove every inserted element"
			}
			{}
		},
	)
	0
}

target = Fuzz.target_with!({
	examples: [],
	name: "setInsert",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
