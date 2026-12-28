app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import SortProbe
import SortIndexed
import pf.Fuzz
import pf.Star

Item : { key : U64, position : U64 }

Input : { pattern : U8, length : U64, period : U64, seed : U64 }

## Cheap pseudo-random mixing, so a pattern can be built from an index alone.
mix : U64, U64 -> U64
mix = |value, seed| value.times_wrap(11400714819323198485).plus_wrap(seed).times_wrap(2654435761)

## Build the key at `index` for the chosen input shape.
##
## Sorting picks its strategy from the runs it finds in the input, so shapes
## like an already sorted list, a reversed list, or a sawtooth reach code that
## uniformly random input almost never does.
key_at : Input, U64 -> U64
key_at = |input, index| {
	period = if (input.period == 0) 1 else input.period
	match input.pattern % 8 {
		0 => index
		1 => input.length - index
		2 => 7
		3 => index % period
		4 => if (index * 2 < input.length) index else input.length - index
		5 => if (mix(index, input.seed) % 64 == 0) mix(index, input.seed) else index
		6 => mix(index, input.seed) % 4
		_ => mix(index, input.seed)
	}
}

build : Input -> List(Item)
build = |input| {
	var $items = List.with_capacity(input.length)
	var $index = 0
	while $index < input.length {
		$items = List.append($items, { key: key_at(input, $index), position: $index })
		$index = $index + 1
	}
	$items
}

shapes : List(Str)
shapes = ["ascending", "descending", "all equal", "sawtooth", "organ pipe", "perturbed", "few keys", "mixed"]

sort : List(Item) -> List(Item)
sort = |items| items.sort_by(|item| item.key)

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.length > 2000 or input.period > 64 {
		return Fuzz.reject
	}

	SortProbe.boundary!(input.length)
	data = build(input)
	{ value, stats } = Star.measure!("sort", || sort(data))
	SortProbe.check_budget!(input.length, Projected, stats)
	SortIndexed.check!(
		{
			length: input.length,
			original: |i| { key: key_at(input, i), position: i },
			position: |item| item.position,
			reindex: |item, position| { ..item, position },
			damage: |item| { ..item, key: item.key.plus_wrap(1) },
			order: |a, b| {
				if a.key == b.key {
					Same
				} else if a.key < b.key {
					Before
				} else {
					After
				}
			},
		},
		value,
	)
	if input.length >= 132 {
		Star.mark!(shapes.get(input.pattern.to_u64() % 8) ?? crash "unknown shape")
	}
	Fuzz.keep
}

sample : U8, U64 -> Input
sample = |pattern, length| { pattern, length, period: 11, seed: 42 }

property = Fuzz.target_with!({
	examples: SortProbe.examples(|n| sample(7, n)).concat(shapes.map_with_index(|name, i|
		Fuzz.example({ name, revision: "1", make: || sample(i.to_u8_wrap(), 2000) }))),
	name: "listSortPatterns",
	generator: Fuzz.map2(
		Fuzz.map2(Fuzz.u8, Fuzz.u64_in(0, 2000), |pattern, length| { pattern, length }),
		Fuzz.map2(Fuzz.u64_in(0, 64), Fuzz.u64, |period, seed| { period, seed }),
		|shape, noise| { pattern: shape.pattern, length: shape.length, period: noise.period, seed: noise.seed },
	),
	test!,
	show: Str.inspect,
}).with_goals(SortProbe.boundaries.concat(SortIndexed.stable_goals).concat(shapes))

target = Star.suite([
	property,
	Bench.in_place({ name: "ascending runs", cases: SortProbe.sizes, setup: |n| build(sample(0, n)), update: sort, max_growth: Linear }),
	Bench.in_place({ name: "descending", cases: SortProbe.sizes, setup: |n| build(sample(1, n)), update: sort, max_growth: Linear }),
	Bench.in_place({ name: "all equal", cases: SortProbe.sizes, setup: |n| build(sample(2, n)), update: sort, max_growth: Linear }),
	Bench.in_place({ name: "sawtooth", cases: SortProbe.sizes, setup: |n| build(sample(3, n)), update: sort, max_growth: NLogN }),
	Bench.in_place({ name: "organ pipe", cases: SortProbe.sizes, setup: |n| build(sample(4, n)), update: sort, max_growth: NLogN }),
])
