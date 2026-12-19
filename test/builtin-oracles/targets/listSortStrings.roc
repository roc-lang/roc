app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import SortProbe
import SortIndexed
import pf.Fuzz
import pf.Star

Order : [Before, Same, After]

## A refcounted item carrying its original position.
##
## Sorting `Str` elements exercises the refcounted path through the sort
## builtin, where every element move has to keep refcounts balanced.
Item : { key : Str, position : U64 }

## Order two strings by their UTF-8 bytes, shorter prefix first.
compare_strs : Str, Str -> Order
compare_strs = |left, right| {
	left_bytes = Str.to_utf8(left)
	right_bytes = Str.to_utf8(right)
	pairs = List.map2(left_bytes, right_bytes, |l, r| (l, r))
	byte_order = List.fold_until(
		pairs,
		Same,
		|_, (l, r)| {
			if l < r {
				Break(Before)
			} else if l > r {
				Break(After)
			} else {
				Continue(Same)
			}
		},
	)
	match byte_order {
		Same => {
			if List.len(left_bytes) < List.len(right_bytes) {
				Before
			} else if List.len(left_bytes) > List.len(right_bytes) {
				After
			} else {
				Same
			}
		}
		other => other
	}
}

# The comparator iterates in place. The oracle above deliberately builds
# byte lists and compares the common prefix separately from the lengths.
compare_items : Item, Item -> Order
compare_items = |left, right| {
	var $rest = right.key.iter_utf8()
	for l in left.key.iter_utf8() {
		match $rest.next() {
			One({ item, rest }) => {
				if l < item {
					return Before
				}
				if l > item {
					return After
				}
				$rest = rest
			}
			Skip(_) => crash "unexpected skipped byte"
			Done => return After
		}
	}
	if (left.key.count_utf8_bytes() == right.key.count_utf8_bytes()) Same else Before
}

items : List(Str) -> List(Item)
items = |values| values.map_with_index(|key, position| { key, position })

sort : List(Item) -> List(Item)
sort = |data| data.sort_with(compare_items)

test! : List(Str) => Fuzz.Outcome
test! = |values| {
	n = values.len()
	if n > 300 or values.any(|s| s.count_utf8_bytes() > 512) {
		return Fuzz.reject
	}
	SortProbe.boundary!(n)
	data = items(values)
	{ value, stats } = Star.measure!("sort", || sort(data))
	SortProbe.check_budget!(n, Direct(32), stats)
	SortIndexed.check!(
		{
			length: n,
			original: |i| { key: values.get(i) ?? crash "missing string", position: i },
			position: |item| item.position,
			reindex: |item, position| { ..item, position },
			damage: |item| { ..item, key: item.key.concat("!") },
			order: |a, b| match compare_strs(a.key, b.key) {
				Same => Same
				Before => Before
				After => After
			},
		},
		value,
	)

	# Read all refcounted strings again after the checker has allocated
	# and freed its scratch. Premature releases must not change their bytes.
	total = value.fold(0, |acc, item| acc + item.key.count_utf8_bytes())
	original = values.fold(0, |acc, key| acc + key.count_utf8_bytes())
	if total != original {
		crash "sorting changed string payload lengths"
	}
	if values.any(|key| key.count_utf8_bytes() == 23) and values.any(|key| key.count_utf8_bytes() == 24) {
		Star.mark!("inline and heap boundary")
	}
	if n >= 132 and values.all(|key| key.count_utf8_bytes() >= 24) {
		Star.mark!("heap partition")
	}
	Fuzz.keep
}

sample : U64 -> List(Str)
sample = |n| SortProbe.sample(n).map(|v| "common heap-backed prefix-${v.to_str()}")

property = Fuzz.target_with!({
	examples: SortProbe.examples(sample).concat([
		Fuzz.example({ name: "prefixes", revision: "1", make: || ["éé", "é", "👋", "", "e", "👋"] }),
		Fuzz.example({ name: "storage", revision: "1", make: || ["a".repeat(24), "a".repeat(23), "a".repeat(23)] }),
	]),
	name: "listSortStrings",
	generator: Fuzz.list(Fuzz.str, 300),
	test!,
	show: Str.inspect,
}).with_goals(SortProbe.boundaries.concat(SortIndexed.stable_goals).concat(["heap partition", "inline and heap boundary"]))

target = Star.suite([
	property,
	Bench.in_place({ name: "heap strings", cases: SortProbe.sizes, setup: |n| items(sample(n)), update: sort, max_growth: NLogN }),
	Bench.workload({ name: "shared heap strings", cases: SortProbe.sizes, setup: |n| items(sample(n)), run: sort, max_growth: NLogN }),
	Bench.in_place({ name: "sliced heap strings", cases: SortProbe.sizes, setup: |n| items(sample(n + 2)).sublist({ start: 1, len: n }), update: sort, max_growth: NLogN }),
])
