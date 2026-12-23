app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import SortProbe
import SortIndexed
import pf.Fuzz
import pf.Star

Order : [Before, Same, After]

Item : { key : U64, position : U64 }

Input : { values : List(U64), seed : U64 }

## A comparison that is neither antisymmetric nor transitive.
##
## The order it reports for a pair depends on a hash of both operands, so it
## contradicts itself freely. A sort given such a comparison may return any
## order it likes, but it must still return a permutation of its input, and it
## must not read or write outside the list while doing so.
inconsistent_compare : U64, Item, Item -> Order
inconsistent_compare = |seed, left, right| {
	mixed = left.key.times_wrap(31).plus_wrap(right.key.times_wrap(7)).plus_wrap(seed)
	match mixed % 3 {
		0 => Before
		1 => Same
		_ => After
	}
}

items : List(U64) -> List(Item)
items = |values| values.map_with_index(|key, position| { key, position })

sort : List(Item), U64 -> List(Item)
sort = |data, seed| data.sort_with(|left, right| inconsistent_compare(seed, left, right))

RefItem : { key : U64, position : U64, tag : Str }

ref_item : U64, U64 -> RefItem
ref_item = |key, position| { key, position, tag: "cmp-tag-${key.to_str()}-padded-past-small" }

test! : Input => Fuzz.Outcome
test! = |input| {
	n = input.values.len()
	if n > 400 {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| run_test!(input))
	Fuzz.keep
}

run_test! : Input => {}
run_test! = |input| {
	n = input.values.len()
	SortProbe.boundary!(n)
	data = items(input.values)
	{ value, stats } = Star.measure!("sort", || sort(data, input.seed))
	SortProbe.check_budget!(n, Direct(16), stats)
	SortIndexed.check!(
		{
			length: n,
			original: |i| { key: input.values.get(i) ?? crash "missing value", position: i },
			position: |item| item.position,
			reindex: |item, position| { ..item, position },
			damage: |item| { ..item, key: item.key.plus_wrap(1) },
			order: |_, _| Unconstrained,
		},
		value,
	)
	ref_data = input.values.map_with_index(ref_item)
	ref_sorted = ref_data.sort_with(|left, right| inconsistent_compare(input.seed, { key: left.key, position: left.position }, { key: right.key, position: right.position }))
	SortIndexed.check!(
		{
			length: n,
			original: |i| ref_item(input.values.get(i) ?? crash "missing value", i),
			position: |item| item.position,
			reindex: |item, position| { ..item, position },
			damage: |item| { ..item, tag: item.tag.concat("!") },
			order: |_, _| Unconstrained,
		},
		ref_sorted,
	)
	if n >= 2 {
		a = value.get(0) ?? crash "missing first"
		b = value.get(1) ?? crash "missing second"
		if inconsistent_compare(input.seed, a, b) == Before and inconsistent_compare(input.seed, b, a) == Before {
			Star.mark!("contradiction")
		}
	}
}

property = Fuzz.target_with!({
	examples: SortProbe.examples(|n| { values: SortProbe.sample(n), seed: n }).append(Fuzz.example({ name: "both before", revision: "1", make: || { values: [0, 0], seed: 0 } })),
	name: "listSortInconsistentCmp",
	generator: Fuzz.map2(Fuzz.list(Fuzz.u64, 400), Fuzz.u64, |values, seed| { values, seed }),
	test!,
	show: Str.inspect,
}).with_goals(SortProbe.boundaries.concat(SortIndexed.goals).concat(["contradiction", "arbitrary permutation"]))

target = Star.suite([
	property,
	Bench.in_place({ name: "contradictory", cases: SortProbe.sizes, setup: |n| items(SortProbe.sample(n)), update: |data| sort(data, 0), max_growth: NLogN }),
])
