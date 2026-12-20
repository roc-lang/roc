app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe

## List.repeat, single, with_capacity, capacity, is_empty, insert, rev,
## prefetched and subscript.
##
## References are explicit loops over freshly built items. repeat and single
## request one buffer (none for zero repeats) and share their one item
## rather than copying it. with_capacity(n) reports at least n and the n
## appends that follow request nothing; a list of zero-sized items never
## allocates and reports the larger of its reservation and its length.
## capacity is at least the length; a uniquely owned list accepts exactly
## that many items without a request, and a seamless slice, which cannot
## grow in place, reports its length. insert and rev request at most one
## buffer. prefetched returns the same list without a request for any index.
## subscript agrees with an independent indexed read.
Input : { keys : List(U8), index : U8, count : U8 }

## `count` copies of the item made from `k`, made once per copy.
copies : U8, U64, (U8, U64 -> a) -> List(a)
copies = |k, count, make| {
	var $out = []
	var $i = 0
	while $i < count {
		$out = $out.append(make(k, 0))
		$i = $i + 1
	}
	$out
}

## `count` heap strings that differ from each other, so none can be shared.
distinct_texts : U64 -> List(Str)
distinct_texts = |count| {
	var $out = []
	var $i = 0
	while $i < count {
		$out = $out.append(ListHoProbe.text((2 * $i + 1).to_u8_wrap(), $i))
		$i = $i + 1
	}
	$out
}

## The items with `item` at position `at`.
inserted : List(a), U64, a -> List(a)
inserted = |items, at, item| {
	var $out = []
	var $i = 0
	while $i <= items.len() {
		if $i == at {
			$out = $out.append(item)
		}
		if $i < items.len() {
			$out = $out.append(items.get($i) ?? crash "inserted index")
		}
		$i = $i + 1
	}
	$out
}

backwards : List(a) -> List(a)
backwards = |items| {
	var $out = []
	var $i = items.len()
	while $i > 0 {
		$i = $i - 1
		$out = $out.append(items.get($i) ?? crash "backwards index")
	}
	$out
}

## Append every item of `extra` to `list`.
fill : List(a), List(a) -> List(a)
fill = |list, extra| {
	var $out = list
	var $i = 0
	while $i < extra.len() {
		$out = $out.append(extra.get($i) ?? crash "fill index")
		$i = $i + 1
	}
	$out
}

CapacityVerdict : [Valid, BelowLength, BelowReserve, SliceGrows]

## The reported capacity of a list of `n` items with this shape. A spare
## list was reserved for n + 8 more items.
capacity_verdict : ListHoProbe.Shape, U64, U64 -> CapacityVerdict
capacity_verdict = |shape, n, cap|
	if cap < n {
		BelowLength
	} else {
		match shape {
			Spare if cap < 2 * n + 8 => BelowReserve
			# An empty sublist of a uniquely owned list reuses its buffer as a
			# plain list rather than becoming a seamless slice.
			Slice if n > 0 and cap != n => SliceGrows
			SharedSlice if cap != n => SliceGrows
			_ => Valid
		}
	}

made! : U8, U64, (U8, U64 -> a), (a -> U64) => {} where [a.is_eq : a, a -> Bool]
made! = |k, count, make, heap| {
	item_heap = heap(make(k, 0))
	expected = copies(k, count, make)
	base = Star.live_alloc_count!()
	repeated = Star.measure!("repeat", || List.repeat(make(k, 0), count))
	now = Star.live_alloc_count!()
	# One item, shared by every copy, or released when there are none.
	ListHoProbe.live!(base, now, ListHoProbe.own(repeated.value) + (if (count > 0) item_heap else 0), || "repeat ${count.to_str()}")
	ListHoProbe.calls!("repeat ${count.to_str()}", item_heap + (if (count > 0) 1 else 0), repeated.stats)
	if repeated.value != expected or repeated.value.capacity() < count {
		crash "repeat ${count.to_str()}: wrong items or capacity"
	}
	if count >= 2 and item_heap > 0 {
		Star.mark!("repeated heap item")
	}
	single = Star.measure!("single", || List.single(make(k, 0)))
	ListHoProbe.calls!("single", item_heap + 1, single.stats)
	if single.value != copies(k, 1, make) {
		crash "single: wrong items"
	}
	# List.single is a one-item literal: its buffer holds exactly that item.
	if single.value.capacity() != 1 {
		crash "single: capacity ${single.value.capacity().to_str()}, expected 1"
	}
}

reserved! : List(U8), U64, (U8, U64 -> a) => {} where [a.is_eq : a, a -> Bool]
reserved! = |keys, count, make| {
	k = keys.get(0) ?? 7
	extra = copies(k, count, make)
	base = Star.live_alloc_count!()
	empty = Star.measure!("with_capacity", || List.with_capacity(count))
	now = Star.live_alloc_count!()
	ListHoProbe.live!(base, now, ListHoProbe.own(empty.value), || "with_capacity ${count.to_str()}")
	ListHoProbe.calls!("with_capacity ${count.to_str()}", if (count > 0) 1 else 0, empty.stats)
	if empty.value.len() != 0 or empty.value.capacity() < count {
		crash "with_capacity ${count.to_str()}: length ${empty.value.len().to_str()}, capacity ${empty.value.capacity().to_str()}"
	}
	filled = Star.measure!("appends after with_capacity", || fill(empty.value, extra))
	ListHoProbe.calls!("${count.to_str()} appends after with_capacity", 0, filled.stats)
	if filled.value != extra {
		crash "appends after with_capacity: wrong items"
	}
	if count > 0 {
		Star.mark!("filled reservation")
	}
}

## Zero-sized items: no allocation, and the larger of the reservation and
## the length.
nothing! : U64 => {}
nothing! = |count| {
	units : List({})
	units = copies(0, count + 3, |_, _| {})
	empty = Star.measure!("with_capacity of {}", || List.with_capacity(count))
	ListHoProbe.calls!("with_capacity of {}", 0, empty.stats)
	if empty.value.capacity() != count {
		crash "with_capacity ${count.to_str()} of {}: capacity ${empty.value.capacity().to_str()}"
	}
	grown = Star.measure!("appends of {}", || fill(empty.value, units))
	ListHoProbe.calls!("appends of {}", 0, grown.stats)
	if grown.value.len() != count + 3 or grown.value.capacity() != count + 3 {
		crash "appending ${(count + 3).to_str()} {} to a reservation of ${count.to_str()}: capacity ${grown.value.capacity().to_str()}"
	}
	repeated = Star.measure!("repeat of {}", || List.repeat({}, count))
	ListHoProbe.calls!("repeat of {}", 0, repeated.stats)
	if repeated.value.len() != count or repeated.value.capacity() < count {
		crash "repeat of {}: wrong length or capacity"
	}
	single_zst = List.single({})
	reversed_zst = Star.measure!("rev of {}", || repeated.value.rev())
	inserted_zst = Star.measure!("insert of {}", || single_zst.insert(0, {}))
	prefetched_zst = Star.measure!("prefetched of {}", || repeated.value.prefetched(0))
	sub_zst = Star.measure!("subscript of {}", || single_zst.subscript(0))
	ListHoProbe.calls!("rev of {}", 0, reversed_zst.stats)
	ListHoProbe.calls!("insert of {}", 0, inserted_zst.stats)
	ListHoProbe.calls!("prefetched of {}", 0, prefetched_zst.stats)
	ListHoProbe.calls!("subscript of {}", 0, sub_zst.stats)
	if reversed_zst.value != List.repeat({}, count) or inserted_zst.value != Ok([{}, {}]) or prefetched_zst.value != List.repeat({}, count) or sub_zst.value != Ok({}) {
		crash "ZST list build ops wrong result"
	}
}

## capacity on every shape, then filling a uniquely owned list to it.
capacity! : List(U8), ListHoProbe.Shape, (U8, U64 -> a), a => {} where [a.is_eq : a, a -> Bool]
capacity! = |keys, shape, make, pad| {
	n = keys.len()
	k = keys.get(0) ?? 3
	expected = ListHoProbe.fresh(keys, make)
	storage = ListHoProbe.owner(keys, make, pad, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	cap = Star.measure!("capacity", || input.capacity())
	ListHoProbe.calls!("capacity", 0, cap.stats)
	verdict = capacity_verdict(shape, n, cap.value)
	if verdict != Valid {
		crash "capacity of a ${ListHoProbe.name(shape)} list of ${n.to_str()}: ${cap.value.to_str()} is ${Str.inspect(verdict)}"
	}
	if ListHoProbe.owned(shape) {
		extra = copies(k, cap.value - n, make)
		full = Star.measure!("fill to capacity", || fill(input, extra))
		ListHoProbe.calls!("filling a ${ListHoProbe.name(shape)} list to its capacity", 0, full.stats)
		if full.value != expected.concat(extra) {
			crash "filling to capacity: wrong items"
		}
		if cap.value > n {
			Star.mark!("spare capacity used")
		}
	} else if input != expected {
		crash "capacity changed a ${ListHoProbe.name(shape)} list"
	}
	if keep != ListHoProbe.snapshot(keys, make, pad, shape) {
		crash "capacity changed the retained alias"
	}
}

shapes! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64) => {} where [a.is_eq : a, a -> Bool]
shapes! = |{ keys, index, .. }, shape, make, pad, heap| {
	n = keys.len()
	retained = ListHoProbe.retains(shape)
	items = ListHoProbe.fresh(keys, make)
	items_heap = ListHoProbe.heap_sum(items, heap)
	kept_items = if (retained) 0 else items_heap
	pad_heap = if (shape == Slice and n > 0) heap(make(253, n + 1)) + heap(make(255, n + 2)) else 0
	_ = ListHoProbe.run!({
		label: "is_empty",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.is_empty(),
		expected: keys.len() == 0,
		storage: ListHoProbe.borrowed,
		owned: 0,
		limit: 0,
	})
	new_item = make(index, 0)
	new_heap = heap(new_item)
	positions = [0, index.to_u64() % (n + 1), n, n + 1, n + 1 + index.to_u64()]
	var $p = 0
	while $p < positions.len() {
		at = positions.get($p) ?? crash "positions"
		ok = at <= n
		_ = ListHoProbe.run!({
			label: "insert at ${at.to_str()}",
			keys,
			shape,
			make,
			pad,
			heap,
			op: |xs| xs.insert(at, make(index, 0)),
			expected: if (ok) Ok(inserted(items, at, new_item)) else Err(OutOfBounds),
			storage: |r| match r {
				Ok(l) => ListHoProbe.own(l)
				Err(_) => 0
			},
			owned: if (ok) kept_items + new_heap else 0,
			limit: new_heap + (if (ok) 1 else 0),
		})
		$p = $p + 1
	}
	_ = ListHoProbe.run!({
		label: "rev",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.rev(),
		expected: backwards(items),
		storage: ListHoProbe.own,
		owned: kept_items + pad_heap,
		limit: if (n == 0) 0 else 1,
	})
	_ = ListHoProbe.run!({
		label: "rev twice",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.rev().rev(),
		expected: items,
		storage: ListHoProbe.own,
		owned: kept_items + pad_heap,
		limit: if (n == 0) 0 else 2,
	})
	for at in [0, n // 2, n + 1000] {
		_ = ListHoProbe.run!({
			label: "prefetched at ${at.to_str()}",
			keys,
			shape,
			make,
			pad,
			heap,
			op: |xs| xs.prefetched(at),
			expected: items,
			storage: if (retained) ListHoProbe.borrowed else ListHoProbe.own,
			owned: kept_items + pad_heap,
			limit: 0,
		})
	}
	reads = if (n > 0) [0, n - 1, n, index.to_u64()] else [0, index.to_u64()]
	for at in reads {
		found = items.get(at)
		_ = ListHoProbe.run!({
			label: "subscript ${at.to_str()}",
			keys,
			shape,
			make,
			pad,
			heap,
			op: |xs| xs.subscript(at),
			expected: found,
			storage: ListHoProbe.borrowed,
			owned: match found {
				Ok(item) if !retained => heap(item)
				_ => 0
			},
			limit: 0,
		})
	}
	capacity!(keys, shape, make, pad)
}

witnesses! : Input => {}
witnesses! = |{ keys, index, count }| {
	n = keys.len()
	items = ListHoProbe.fresh(keys, ListHoProbe.u64)
	if n >= 1 {
		at = index.to_u64() % n
		if inserted(items, at + 1, 999) == inserted(items, at, 999) {
			crash "an insert one place late went undetected"
		}
		Star.mark!("mutant:insert one late")
		# A wrapping read answers Ok where the index is out of bounds.
		if items.get(n % n) == items.get(n) {
			crash "a wrapping subscript went undetected"
		}
		Star.mark!("mutant:wrapping subscript")
	}
	if n >= 2 and items.get(0) != items.get(n - 1) {
		if backwards(items) == items {
			crash "an unreversed rev went undetected"
		}
		Star.mark!("mutant:unreversed")
	}
	if capacity_verdict(Spare, n, n) != BelowReserve or capacity_verdict(SharedSlice, n, n + 1) != SliceGrows {
		crash "a capacity that ignores the reservation or lets a slice grow went undetected"
	}
	Star.mark!("mutant:capacity as length")
	c = count.to_u64()
	if c >= 2 {
		# Appending to an unreserved list requests memory.
		extra = copies(1, c, ListHoProbe.u64)
		unreserved = Star.measure!("unreserved control", || fill([], extra))
		if unreserved.value != extra or unreserved.stats.allocs + unreserved.stats.reallocs == 0 {
			crash "an ignored reservation went undetected"
		}
		Star.mark!("mutant:ignored reservation")
		# Making a distinct heap item per copy keeps more than one allocation.
		base = Star.live_alloc_count!()
		each = Star.measure!("copied item control", || distinct_texts(c))
		now = Star.live_alloc_count!()
		expected = ListHoProbe.own(each.value) + 1
		if ListHoProbe.balance(base + expected, now) != Leaked or each.value != distinct_texts(c) {
			crash "a copied repeat item went undetected"
		}
		Star.mark!("mutant:copied repeat item")
	}
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys, index, count } = input
	if keys.len() > 40 or count > 48 {
		return Fuzz.reject
	}
	c = count.to_u64()
	k = keys.get(0) ?? index
	base = Star.live_alloc_count!()
	made!(k, c, ListHoProbe.u64, ListHoProbe.heap_none)
	made!(k, c, ListHoProbe.text, ListHoProbe.heap_text)
	made!(k, c, ListHoProbe.texts, ListHoProbe.heap_texts)
	ListHoProbe.settled!(base, || "repeat and single")
	reserved!(keys, c, ListHoProbe.u64)
	reserved!(keys, c, ListHoProbe.text)
	reserved!(keys, c, ListHoProbe.texts)
	nothing!(c)
	ListHoProbe.settled!(base, || "with_capacity")
	for shape in ListHoProbe.shapes {
		shapes!(input, shape, ListHoProbe.u64, 0, ListHoProbe.heap_none)
		shapes!(input, shape, ListHoProbe.text, "", ListHoProbe.heap_text)
		shapes!(input, shape, ListHoProbe.texts, [], ListHoProbe.heap_texts)
		ListHoProbe.settled!(base, || "${ListHoProbe.name(shape)} list builtins")
	}
	if keys.is_empty() {
		Star.mark!("empty")
	}
	if c == 0 {
		Star.mark!("zero count")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8), U8, U8 -> Fuzz.Example(Input)
example = |name, keys, index, count| Fuzz.example({ name, revision: "1", make: || { keys, index, count } })

property = Fuzz.target_with!({
	name: "listHoBuild",
	generator: { keys: ListHoProbe.small, index: Fuzz.u8, count: Fuzz.u8_in(0, 48) }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], 0, 0),
		example("empty with count", [], 3, 5),
		example("singleton", [5], 1, 1),
		example("heap repeat", [9, 1, 2], 2, 7),
		example("inline repeat", [8, 4], 1, 3),
		example("index past the end", ListHoProbe.ramp(8, 3), 200, 2),
		example("wide", ListHoProbe.ramp(40, 1), 13, 48),
		example("palindrome", [1, 2, 3, 2, 1], 2, 4),
	],
}).with_goals([
	"empty",
	"zero count",
	"repeated heap item",
	"filled reservation",
	"spare capacity used",
	"mutant:insert one late",
	"mutant:wrapping subscript",
	"mutant:unreversed",
	"mutant:capacity as length",
	"mutant:ignored reservation",
	"mutant:copied repeat item",
])

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.workload({ name: "repeat", cases: ListHoProbe.sizes, setup: |n| n, run: |n| List.repeat(1.U64, n), max_growth: Linear }),
	Bench.workload({ name: "fill a reservation", cases: ListHoProbe.sizes, setup: numbers, run: |xs| fill(List.with_capacity(xs.len()), xs), max_growth: Linear }),
	Bench.workload({ name: "insert at the front", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.insert(0, 1), max_growth: Linear }),
	Bench.workload({ name: "rev", cases: ListHoProbe.sizes, setup: numbers, run: List.rev, max_growth: Linear }),
])
