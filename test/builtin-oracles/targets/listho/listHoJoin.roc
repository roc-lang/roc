app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe
import OraclePolicy

## List.join, join_map and intersperse.
##
## The reference concatenates or interleaves freshly built items in explicit
## loops. join counts the items first and fills one buffer of exactly that
## size, so it requests at most one buffer, none when there are no items, and
## never more bytes than that buffer needs. Every inner list has its own
## storage shape, and the outer list has one too. The joined items are shared
## with the inner lists, so after the call each item allocation is alive
## exactly once, and an inner list's buffer is alive only while an alias or
## the retained outer list still refers to it.
##
## join_map may request the mapped outer list, the joined buffer and what its
## transform allocates. intersperse requests one buffer for two or more items
## and otherwise returns its input as it is; a heap separator repeated between
## the items stays one allocation.
Input : { groups : List(List(U8)), sep : U8, rule : U8 }

## The items of every group, in order, built fresh.
flatten : List(List(U8)), (U8, U64 -> a) -> List(a)
flatten = |groups, make| {
	var $out = []
	var $g = 0
	while $g < groups.len() {
		keys = groups.get($g) ?? crash "flatten group"
		var $i = 0
		while $i < keys.len() {
			$out = $out.append(make(keys.get($i) ?? crash "flatten key", $i))
			$i = $i + 1
		}
		$g = $g + 1
	}
	$out
}

## The items with the separator between each adjacent pair.
interleave : List(a), a -> List(a)
interleave = |items, sep| {
	var $out = []
	var $i = 0
	while $i < items.len() {
		if $i > 0 {
			$out = $out.append(sep)
		}
		$out = $out.append(items.get($i) ?? crash "interleave index")
		$i = $i + 1
	}
	$out
}

## Each item twice, in order.
twice : List(a) -> List(a)
twice = |items| {
	var $out = []
	var $i = 0
	while $i < items.len() {
		item = items.get($i) ?? crash "twice index"
		$out = $out.append(item).append(item)
		$i = $i + 1
	}
	$out
}

## The items for which `drop` does not hold, in order.
without : List(a), (a -> Bool) -> List(a)
without = |items, drop| {
	var $out = []
	var $i = 0
	while $i < items.len() {
		item = items.get($i) ?? crash "without index"
		if !drop(item) {
			$out = $out.append(item)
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

## At most one buffer for `total` items of `width` bytes plus its header,
## and none when there are no items.
sized : U64, U64, Star.Stats -> Bool
sized = |total, width, stats|
	if total == 0 {
		stats.allocs + stats.reallocs == 0
	} else {
		stats.allocs + stats.reallocs <= 1 and stats.requested_bytes <= 32 + width * total
	}

## The storage of the outer list: inner list g, with the outer shape
## rotated by g + 1, appended as its input view; slices of the outer list get
## an empty pad at each end. Each inner alias is appended to `keeps` by the
## caller's second pass over the same storages, so no record holds an input.
inner_shape : ListHoProbe.Shape, U64 -> ListHoProbe.Shape
inner_shape = |shape, g| ListHoProbe.rotate(shape, g + 1)

framing : ListHoProbe.Shape -> Bool
framing = |shape| match shape {
	Slice => True
	SharedSlice => True
	_ => False
}

## Inner g's storage buffer, if it has one.
buffer : List(a) -> U64
buffer = |storage| if (storage.capacity() > 0) 1 else 0

## What the retained outer alias must still hold.
outer_snapshot : List(List(U8)), ListHoProbe.Shape, (U8, U64 -> a) -> List(List(a))
outer_snapshot = |groups, shape, make| {
	var $out = []
	var $g = 0
	while $g < groups.len() {
		$out = $out.append(ListHoProbe.fresh(groups.get($g) ?? crash "outer_snapshot group", make))
		$g = $g + 1
	}
	match shape {
		Shared => $out
		SharedSlice => [[]].concat($out).append([])
		_ => []
	}
}

inner_snapshots : List(List(U8)), ListHoProbe.Shape, (U8, U64 -> a), a -> List(List(a))
inner_snapshots = |groups, shape, make, pad| {
	var $out = []
	var $g = 0
	while $g < groups.len() {
		$out = $out.append(ListHoProbe.snapshot(groups.get($g) ?? crash "inner_snapshots group", make, pad, ListHoProbe.rotate(shape, $g + 1)))
		$g = $g + 1
	}
	$out
}

join! : List(List(U8)), ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), U64 => {} where [a.is_eq : a, a -> Bool]
join! = |groups, shape, make, pad, heap, width| {
	expected = flatten(groups, make)
	total = expected.len()
	items_heap = ListHoProbe.heap_sum(expected, heap)
	keep_expected = outer_snapshot(groups, shape, make)
	inner_expected = inner_snapshots(groups, shape, make, pad)
	what = "join of ${groups.len().to_str()} lists into ${total.to_str()} items with a ${ListHoProbe.name(shape)} outer list"
	m = groups.len()
	base = Star.live_alloc_count!()
	var $items = if (framing(shape)) List.with_capacity(m + 2).append([]) else List.with_capacity(m)
	var $keeps = List.with_capacity(m)
	var $through_outer = 0
	var $through_alias = 0
	var $retained_pads = 0
	var $outer_slice_pads = 0
	var $g = 0
	while $g < m {
		inner = inner_shape(shape, $g)
		storage = ListHoProbe.owner(groups.get($g) ?? crash "join group", make, pad, inner)
		if ListHoProbe.retains(inner) {
			$through_alias = $through_alias + buffer(storage)
			if inner == SharedSlice {
				front = heap(storage.get(0) ?? crash "join front pad")
				back = heap(storage.get(storage.len() - 1) ?? crash "join back pad")
				$retained_pads = $retained_pads + front + back
			}
		} else {
			$through_outer = $through_outer + buffer(storage)
			if inner == Slice and !(groups.get($g) ?? []).is_empty() {
				front = heap(storage.get(0) ?? crash "join outer front pad")
				back = heap(storage.get(storage.len() - 1) ?? crash "join outer back pad")
				$outer_slice_pads = $outer_slice_pads + front + back
			}
		}
		$keeps = $keeps.append(ListHoProbe.alias(storage, inner))
		$items = $items.append(ListHoProbe.view(storage, inner))
		$g = $g + 1
	}
	outer = if (framing(shape)) $items.append([]) else if (shape == Spare) $items.reserve(m + 8) else $items
	inner_keeps = $keeps
	through_outer = $through_outer
	through_alias = $through_alias
	retained_pads = $retained_pads
	outer_slice_pads = $outer_slice_pads
	keep = ListHoProbe.alias(outer, shape)
	input = ListHoProbe.view(outer, shape)
	joined = Star.measure!("join", || input.join())
	now = Star.live_alloc_count!()
	retained = ListHoProbe.retains(shape)
	outer_buffers = if (retained and keep.capacity() > 0) 1 else 0
	inner_buffers = through_alias + retained_pads + (if (retained) through_outer + outer_slice_pads else 0)
	# The list of inner aliases is the test's own and stays alive too.
	ListHoProbe.live!(base, now, items_heap + ListHoProbe.own(joined.value) + outer_buffers + inner_buffers + ListHoProbe.own(inner_keeps), || what)
	if OraclePolicy.lss_violated(!sized(total, width, joined.stats)) {
		crash "${what}: more than one buffer of ${total.to_str()} items: ${Str.inspect(joined.stats)}"
	}
	if joined.value != expected {
		crash "${what}: wrong items"
	}
	if joined.value.capacity() < total {
		crash "${what}: capacity below the joined length"
	}
	if keep != keep_expected or inner_keeps != inner_expected {
		crash "${what}: a retained list changed"
	}
	if total > 0 and through_alias > 0 and through_outer > 0 {
		Star.mark!("mixed inner shapes")
	}
}

## Each item becomes two copies of itself, or vanishes, so the transform
## allocates one small list per item it keeps.
join_map! : List(U8), U8, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64) => {} where [a.is_eq : a, a -> Bool]
join_map! = |keys, rule, shape, make, pad, key, heap| {
	n = keys.len()
	retained = ListHoProbe.retains(shape)
	items = ListHoProbe.fresh(keys, make)
	_ = ListHoProbe.run!({
		label: "join_map doubled",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.join_map(|x| [x, x]),
		expected: twice(items),
		storage: ListHoProbe.own,
		owned: if (retained) 0 else ListHoProbe.heap_sum(items, heap),
		limit: if (n == 0) 0 else n + 2,
	})
	drop = |x| key(x) % (rule % 3 + 2).to_u64() == 0
	survivors = without(items, drop)
	_ = ListHoProbe.run!({
		label: "join_map filtered",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.join_map(|x| if (drop(x)) [] else [x]),
		expected: survivors,
		storage: ListHoProbe.own,
		owned: if (retained) 0 else ListHoProbe.heap_sum(survivors, heap),
		limit: if (n == 0) 0 else survivors.len() + 2,
	})
	{}
}

## The separator is built inside the measured call, so its one allocation
## counts there, and it stays alive only when the result refers to it.
intersperse! : List(U8), U8, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64) => {} where [a.is_eq : a, a -> Bool]
intersperse! = |keys, sep, shape, make, pad, heap| {
	n = keys.len()
	retained = ListHoProbe.retains(shape)
	sep_heap = heap(make(sep, 0))
	pad_heap = if (shape == Slice and n == 1) heap(make(253, n + 1)) + heap(make(255, n + 2)) else 0
	items = ListHoProbe.fresh(keys, make)
	stats = ListHoProbe.run!({
		label: "intersperse",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.intersperse(make(sep, 0)),
		expected: interleave(items, make(sep, 0)),
		storage: if (n < 2 and retained) ListHoProbe.borrowed else ListHoProbe.own,
		owned: (if (retained) 0 else ListHoProbe.heap_sum(items, heap)) + (if (n >= 2) sep_heap else pad_heap),
		limit: sep_heap + (if (n >= 2) 1 else 0),
	})
	if n >= 3 and sep_heap > 0 {
		Star.mark!("heap separator")
	}
	if n < 2 and stats.allocs == sep_heap {
		Star.mark!("short input returned")
	}
}

witnesses! : Input => {}
witnesses! = |{ groups, sep, .. }| {
	expected = flatten(groups, ListHoProbe.u64)
	nonempty = without(groups, |g| g.len() == 0)
	if nonempty.len() >= 2 {
		last_dropped = flatten(nonempty.drop_last(1), ListHoProbe.u64)
		if last_dropped == expected {
			crash "a dropped inner list went undetected"
		}
		Star.mark!("mutant:dropped inner list")
		if flatten(backwards(nonempty), ListHoProbe.u64) != expected {
			Star.mark!("mutant:reversed inner lists")
		}
	}
	if expected.len() >= 2 {
		items = flatten(groups, ListHoProbe.u64)
		leading = [sep.to_u64()].concat(interleave(items, sep.to_u64()))
		if leading == interleave(items, sep.to_u64()) {
			crash "a leading separator went undetected"
		}
		Star.mark!("mutant:leading separator")
	}
	if expected.len() >= 16 {
		# Appending item by item to an unsized list grows it repeatedly.
		grown = Star.measure!("unsized control", || flatten(groups, ListHoProbe.u64))
		if grown.value != expected or sized(expected.len(), 8, grown.stats) {
			crash "an unsized join buffer went undetected"
		}
		Star.mark!("mutant:unsized buffer")
	}
	if !expected.is_empty() {
		# An inner list still alive after the join is one allocation too many.
		base = Star.live_alloc_count!()
		# Built from the input and compared by contents afterwards, so the
		# compiler can neither fold it nor release it early.
		inner = flatten(groups, ListHoProbe.u64)
		joined = Star.measure!("retained control", || [inner].join())
		now = Star.live_alloc_count!()
		if ListHoProbe.balance(base + ListHoProbe.own(joined.value), now) != Leaked or inner != expected or joined.value != expected or groups.is_empty() {
			crash "an inner list kept alive past the join went undetected"
		}
		Star.mark!("mutant:retained inner list")
	}
}

too_long : List(List(U8)) -> Bool
too_long = |groups| {
	var $i = 0
	while $i < groups.len() {
		if (groups.get($i) ?? []).len() > 12 {
			return True
		}
		$i = $i + 1
	}
	groups.len() > 8
}

zst! : List(List(U8)), List(U8), ListHoProbe.Shape => {}
zst! = |groups, keys, shape| {
	n = keys.len()
	base = Star.live_alloc_count!()
	var $outer = List.with_capacity(groups.len())
	var $total = 0
	var $g = 0
	while $g < groups.len() {
		gl = (groups.get($g) ?? []).len()
		$total = $total + gl
		$outer = $outer.append(List.repeat({}, gl))
		$g = $g + 1
	}
	outer = $outer
	total = $total
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	res = Star.measure!(
		"zst join",
		|| {
			j = outer.join()
			jm = input.join_map(|{}| [{}, {}])
			sp = input.intersperse({})
			(j, jm, sp)
		},
	)
	now = Star.live_alloc_count!()
	(j, jm, sp) = res.value
	expected_sp = if (n < 2) List.repeat({}, n) else List.repeat({}, 2 * n - 1)
	if j != List.repeat({}, total) or jm != List.repeat({}, 2 * total_of(keys)) or sp != expected_sp or keep != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST list join/intersperse wrong result"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list join")
}

total_of : List(U8) -> U64
total_of = |keys| keys.len()

test! : Input => Fuzz.Outcome
test! = |input| {
	{ groups, sep, rule } = input
	if too_long(groups) {
		return Fuzz.reject
	}
	keys = flatten(groups, |k, _| k)
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		join!(groups, shape, ListHoProbe.u64, 0, ListHoProbe.heap_none, 8)
		join!(groups, shape, ListHoProbe.text, "", ListHoProbe.heap_text, 24)
		join!(groups, shape, ListHoProbe.texts, [], ListHoProbe.heap_texts, 24)
		ListHoProbe.settled!(base, || "join with a ${ListHoProbe.name(shape)} outer list")
		join_map!(keys, rule, shape, ListHoProbe.u64, 0, |x| x, ListHoProbe.heap_none)
		join_map!(keys, rule, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text)
		join_map!(keys, rule, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts)
		ListHoProbe.settled!(base, || "join_map on a ${ListHoProbe.name(shape)} list")
		intersperse!(keys, sep, shape, ListHoProbe.u64, 0, ListHoProbe.heap_none)
		intersperse!(keys, sep, shape, ListHoProbe.text, "", ListHoProbe.heap_text)
		intersperse!(keys, sep, shape, ListHoProbe.texts, [], ListHoProbe.heap_texts)
		zst!(groups, keys, shape)
		ListHoProbe.settled!(base, || "intersperse on a ${ListHoProbe.name(shape)} list")
	}
	if groups.is_empty() {
		Star.mark!("no lists")
	} else if keys.is_empty() {
		Star.mark!("only empty lists")
	}
	if keys.len() == 1 {
		Star.mark!("single item")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(List(U8)), U8, U8 -> Fuzz.Example(Input)
example = |name, groups, sep, rule| Fuzz.example({ name, revision: "1", make: || { groups, sep, rule } })

property = Fuzz.target_with!({
	name: "listHoJoin",
	generator: { groups: Fuzz.list(Fuzz.list(Fuzz.u8, 12), 8), sep: Fuzz.u8, rule: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("no lists", [], 1, 0),
		example("only empty lists", [[], [], []], 5, 1),
		example("single item", [[], [7], []], 4, 2),
		example("two items", [[3, 9]], 5, 0),
		example("inline separator", [[1, 2], [3]], 8, 1),
		example("heap separator", [[1, 2, 3], [5, 6, 7, 9]], 255, 2),
		example("mixed shapes", [[1, 2], [], [5, 6, 7], [8], [9, 10, 11], [12, 13]], 13, 0),
		example("full", List.repeat(ListHoProbe.ramp(12, 5), 8), 6, 1),
	],
}).with_goals([
	"no lists",
	"only empty lists",
	"single item",
	"mixed inner shapes",
	"heap separator",
	"short input returned",
	"mutant:dropped inner list",
	"mutant:reversed inner lists",
	"mutant:leading separator",
	"mutant:unsized buffer",
	"mutant:retained inner list",
])

target = Star.suite([
	property,
	Bench.workload({ name: "join small lists", cases: ListHoProbe.sizes, setup: |n| List.repeat([1.U64, 2, 3, 4], n // 4), run: List.join, max_growth: Linear }),
	Bench.workload({ name: "join_map", cases: ListHoProbe.sizes, setup: |n| List.repeat(1.U64, n), run: |xs| xs.join_map(|x| [x, x]), max_growth: Linear }),
	Bench.workload({ name: "intersperse", cases: ListHoProbe.sizes, setup: |n| List.repeat(1.U64, n), run: |xs| xs.intersperse(0), max_growth: Linear }),
])
