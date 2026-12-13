app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Fuzz
import pf.Star

## Asserts both directions of `Dict.insert`'s uniqueness contract, using the
## platform's allocation counters rather than the dictionary's contents.
##
## `Dict.insert` mutates its entries and Robin Hood bucket tables in place when
## it owns them uniquely, and must copy them when it does not. Both halves of
## that contract are invisible to a content property, because a copying insert
## still computes the right answer -- the regression is in cost, not in the
## result. The two halves fail in opposite directions:
##
##   * Losing uniqueness makes every insert reallocate. Correct, but a large
##     performance regression.
##   * Wrongly keeping it makes an insert write through a shared backing store
##     and corrupt an alias. See `dictInsertAlias` for the content side of that.
##
## So this target measures a uniquely owned, pre-sized dict (which must not
## allocate at all) against the same inserts performed while an alias is held
## (which must allocate, or copy-on-write did not happen).
main! : List(U8) => U8
main! = |data| {
	# Use the input length directly so a reproducer's size equals the observed
	# allocation count when uniqueness is lost.
	n = List.len(data)

	# Pre-size outside the measured region: `with_capacity` allocates the
	# entries and bucket lists itself.
	unique_start = Dict.with_capacity(n)
	unique = Star.expect_allocs_at_most!(
		0,
		|| {
			var $dict = unique_start
			var $i = 0
			while $i < n {
				$dict = Dict.insert($dict, $i, $i)
				$i = $i + 1
			}
			$dict
		},
	)

	# The same inserts with a second reference held across them. Seed `base`
	# with one runtime-dependent entry so `alias` owns a non-empty backing store
	# whose contents must stay live across the measured region (reading only
	# `Dict.len(alias)` lets the compiler drop the backing buffer early).
	base = Dict.with_capacity(n + 1) |> Dict.insert(n, n)
	alias = base
	# An empty input inserts nothing, so there is nothing to copy.
	shared = Star.expect_allocs_at_least!(
		if (n == 0) 0 else 1,
		|| {
			var $dict = base
			var $j = 0
			while $j < n {
				$dict = Dict.insert($dict, $j, $j)
				$j = $j + 1
			}
			$dict
		},
	)

	# Use every dict after the measured regions so none can be optimised away,
	# and read `alias`'s backing store through a key computed from `shared` so
	# the lookup cannot be hoisted ahead of the inserts above.
	if Dict.len(unique) != n or Dict.len(shared) != n + 1 {
		crash "a dict did not contain every inserted key"
	}
	sentinel = Dict.len(shared) - 1
	if Dict.len(alias) != 1 or Dict.get(alias, sentinel) != Ok(n) or (n > 0 and Dict.contains(alias, 0)) {
		crash "the retained alias observed the inserts made through its copy"
	}

	0
}

target = Fuzz.target_with!({
	examples: [],
	name: "dictInsertUniqueness",
	generator: Fuzz.raw_bytes,
	test!: |input| {
		_ = main!(input)
		Fuzz.keep
	},
	show: Str.inspect,
})
