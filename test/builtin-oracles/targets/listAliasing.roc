app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star

## The list supplies both the elements to read and the initial accumulator.
## Each append must leave the remaining input elements unchanged.
double_items : List(U64) -> List(U64)
double_items = |items| items.fold(items, |state, item| state.append(item))

## The source window and the range within it each contribute an offset.
append_offset : List(U64) -> List(U64)
append_offset = |items| {
	width = items.len() // 2
	window = items.sublist({ start: 1, len: width })
	items.append_sublist(window, { start: 1, len: width })
}

## The source spans both sides of the destination window on larger inputs.
append_sibling : List(U64) -> List(U64)
append_sibling = |items| {
	left = items.sublist({ start: 2, len: items.len() // 2 })
	right = items.sublist({ start: 1, len: items.len() })
	left.append_sublist(right, { start: 0, len: items.len() })
}

## Build the expected contents one element at a time, independently of slicing.
copy_range : List(U64), U64, U64 -> List(U64)
copy_range = |items, start, end| {
	var $out = []
	var $index = start
	while $index < end and $index < items.len() {
		$out = $out.append(items.get($index) ?? crash "missing list element")
		$index = $index + 1
	}
	$out
}

test! : List(U64) => Fuzz.Outcome
test! = |items| {
	snapshot = copy_range(items, 0, items.len())
	width = snapshot.len() // 2

	# The input stays live across both appends. Each can allocate one buffer
	# for the result, including when a range is clamped to the source length.
	combined = Star.expect_allocs_at_most!(1, || append_offset(items))
	if combined != snapshot.concat(copy_range(snapshot, 2, 1 + width)) {
		crash "offset append disagreed with the indexed copy"
	}
	siblings = Star.expect_allocs_at_most!(1, || append_sibling(items))
	if siblings != copy_range(snapshot, 2, 2 + width).concat(copy_range(snapshot, 1, snapshot.len())) {
		crash "sibling append disagreed with the indexed copy"
	}
	if double_items(items) != snapshot.concat(snapshot) {
		crash "fold disagreed with concatenation"
	}
	if items != snapshot {
		crash "a list operation changed its shared input"
	}
	Fuzz.keep
}

sample : U64 -> List(U64)
sample = |n| List.repeat(0.U64, n).map_with_index(|_, index| index)

aliases = Fuzz.target_with!({
	name: "listAliasing",
	generator: Fuzz.list(Fuzz.u64, 512),
	test!,
	show: Str.inspect,
	examples: [0.U64, 1, 2, 3, 4, 5, 8, 31, 32, 63, 128, 257, 512].map(|n|
		Fuzz.example({ name: "length-${n.to_str()}", revision: "1", make: || sample(n) })),
})

sizes : List(U64)
sizes = [256, 512, 1024, 2048, 4096, 8192]

target = Star.suite([
	aliases,
	Bench.workload({ name: "offset append", cases: sizes, setup: sample, run: append_offset, max_growth: Linear }),
	Bench.workload({ name: "sibling append", cases: sizes, setup: sample, run: append_sibling, max_growth: Linear }),
	Bench.workload({ name: "mixed fold", cases: sizes, setup: sample, run: double_items, max_growth: Linear }),
])
