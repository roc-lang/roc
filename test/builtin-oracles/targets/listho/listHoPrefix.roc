app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe
import OraclePolicy

## List.take_first, take_last, drop_first, drop_last, split_at, keep_until
## and keep_while.
##
## Each result is a contiguous window of the input, computed here from
## explicit indices. Builtin.roc builds every one from List.sublist, and
## keep_until documents that no items are copied and no list is allocated:
## the window shares the input's storage. So each call must request nothing.
## Items outside the window may stay alive until the view is dropped, but
## everything must be released once it is.
##
## keep_until and keep_while must stop calling the predicate at the first
## item that ends the prefix. A poisoned item placed after it crashes if the
## predicate ever sees it.
Input : { keys : List(U8), count : U8, rule : U8 }

## The items at indices start up to (not including) end, built fresh.
window : List(U8), U64, U64, (U8, U64 -> a) -> List(a)
window = |keys, start, end, make| {
	var $out = []
	var $i = start
	while $i < end and $i < keys.len() {
		$out = $out.append(make(keys.get($i) ?? crash "window index", $i))
		$i = $i + 1
	}
	$out
}

## Index of the first item for which `stop` holds, or the length.
first_stop : List(U8), (U8, U64 -> a), (a -> U64), (U64 -> Bool) -> U64
first_stop = |keys, make, key, stop| {
	var $i = 0
	while $i < keys.len() {
		if stop(key(make(keys.get($i) ?? crash "first_stop index", $i))) {
			return $i
		}
		$i = $i + 1
	}
	keys.len()
}

stops : U8, U64 -> Bool
stops = |rule, key| key % (rule % 7 + 2).to_u64() == 0

clamp : U64, U64 -> U64
clamp = |x, n| if (x > n) n else x

## The result's own storage: a view of a retained alias owns nothing.
view_storage : ListHoProbe.Shape -> (List(a) -> U64)
view_storage = |shape| if (ListHoProbe.retains(shape)) ListHoProbe.borrowed else ListHoProbe.own

views! : List(U8), U64, U8, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64) => {} where [a.is_eq : a, a -> Bool]
views! = |keys, k, rule, shape, make, pad, key, heap| {
	n = keys.len()
	retained = ListHoProbe.retains(shape)
	all_heap = ListHoProbe.heap_sum(ListHoProbe.fresh(keys, make), heap)
	storage = view_storage(shape)
	pad_heap = if (shape == Slice and n > 0) heap(make(253, n + 1)) + heap(make(255, n + 2)) else 0
	check! = |label, start, end, op| {
		expected = window(keys, start, end, make)
		inside = ListHoProbe.heap_sum(expected, heap)
		slice_pads = if (expected.is_empty()) 0 else pad_heap
		least = if (retained) 0 else inside + slice_pads
		slack = if (retained) 0 else all_heap - inside
		_ = ListHoProbe.run_within!(
			{ label, keys, shape, make, pad, heap, op, expected, storage, owned: least, limit: 0 },
			slack,
		)
		{}
	}
	check!("take_first", 0, clamp(k, n), |xs| xs.take_first(k))
	check!("take_last", n - clamp(k, n), n, |xs| xs.take_last(k))
	check!("drop_first", clamp(k, n), n, |xs| xs.drop_first(k))
	check!("drop_last", 0, n - clamp(k, n), |xs| xs.drop_last(k))
	stop = first_stop(keys, make, key, |x| stops(rule, x))
	check!("keep_until", 0, stop, |xs| xs.keep_until(|x| stops(rule, key(x))))
	go = first_stop(keys, make, key, |x| !stops(rule, x))
	check!("keep_while", 0, go, |xs| xs.keep_while(|x| stops(rule, key(x))))

	before = window(keys, 0, clamp(k, n), make)
	others = window(keys, clamp(k, n), n, make)
	split_storage = |r| if (retained) 0 else if (r.before.capacity() > 0 or r.others.capacity() > 0) 1 else 0
	reachable = ListHoProbe.heap_sum(before, heap) + ListHoProbe.heap_sum(others, heap)
	_ = ListHoProbe.run_within!(
		{
			label: "split_at",
			keys,
			shape,
			make,
			pad,
			heap,
			op: |xs| xs.split_at(k),
			expected: { before, others },
			storage: split_storage,
			owned: if (retained) 0 else reachable + pad_heap,
			limit: 0,
		},
		if (retained) 0 else all_heap - reachable,
	)
	{}
}

poison : U64
poison = 1000000

## The predicate crashes on the poisoned item, which follows the item that
## ends the prefix.
early_exit! : List(U8), U8 => {}
early_exit! = |keys, rule| {
	stop = first_stop(keys, ListHoProbe.u64, |x| x, |x| stops(rule, x))
	if stop < keys.len() {
		poisoned = ListHoProbe.fresh(keys, ListHoProbe.u64).append(poison)
		until = Star.measure!(
			"poisoned keep_until",
			|| poisoned.keep_until(|x| if (x == poison) crash "keep_until called its predicate after the first match" else stops(rule, x)),
		)
		ListHoProbe.calls!("poisoned keep_until", 0, until.stats)
		if until.value != window(keys, 0, stop, ListHoProbe.u64) {
			crash "poisoned keep_until returned the wrong prefix"
		}
		Star.mark!("stopped early")
	}
	go = first_stop(keys, ListHoProbe.u64, |x| x, |x| !stops(rule, x))
	if go < keys.len() {
		poisoned = ListHoProbe.fresh(keys, ListHoProbe.u64).append(poison)
		while_result = poisoned.keep_while(|x| if (x == poison) crash "keep_while called its predicate after the first rejection" else stops(rule, x))
		if while_result != window(keys, 0, go, ListHoProbe.u64) {
			crash "poisoned keep_while returned the wrong prefix"
		}
	}
}

witnesses! : Input => {}
witnesses! = |{ keys, count, rule }| {
	n = keys.len()
	k = count.to_u64()
	if k > 0 and k < n {
		first = window(keys, 0, k, ListHoProbe.u64)
		last = window(keys, n - k, n, ListHoProbe.u64)
		if first != last {
			if last == first {
				crash "taking from the wrong end went undetected"
			}
			Star.mark!("mutant:wrong end")
		}
		if window(keys, 0, k + 1, ListHoProbe.u64) == first {
			crash "an off-by-one take went undetected"
		}
		Star.mark!("mutant:off by one")
		# Copying the window instead of sharing exceeds the zero-request
		# ceiling.
		items = ListHoProbe.fresh(keys, ListHoProbe.u64)
		copied = Star.measure!("copy control", || window(keys, 0, k, |_, i| items.get(i) ?? 0))
		if copied.value != first or copied.stats.allocs + copied.stats.reallocs == 0 {
			crash "a copied window went undetected"
		}
		Star.mark!("mutant:copied window")
	}
	stop = first_stop(keys, ListHoProbe.u64, |x| x, |x| stops(rule, x))
	if stop < n and stop + 1 < n {
		# Skipping the stopping item and continuing is keep_if, not keep_until.
		filtered = ListHoProbe.fresh(keys, ListHoProbe.u64).drop_if(|x| stops(rule, x))
		if filtered.len() > stop and filtered == window(keys, 0, stop, ListHoProbe.u64) {
			crash "filtering past the first stop went undetected"
		}
		if filtered.len() > stop {
			Star.mark!("mutant:filtered past stop")
		}
	}
}

zst! : List(U8), U64, U8, ListHoProbe.Shape => {}
zst! = |keys, k, rule, shape| {
	stop = rule % 2 == 0
	n = keys.len()
	c = clamp(k, n)
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	res = Star.measure!(
		"zst prefix",
		|| (
			input.take_first(k),
			input.take_last(k),
			input.drop_first(k),
			input.drop_last(k),
			input.keep_until(|{}| stop),
			input.keep_while(|{}| !stop),
			input.split_at(k),
		),
	)
	now = Star.live_alloc_count!()
	(tf, tl, df, dl, ku, kw, sp) = res.value
	if tf != List.repeat({}, c) or tl != List.repeat({}, c) or df != List.repeat({}, n - c) or dl != List.repeat({}, n - c) or ku != (if (stop) [] else List.repeat({}, n)) or kw != (if (stop) [] else List.repeat({}, n)) or sp.before != List.repeat({}, c) or sp.others != List.repeat({}, n - c) or keep != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST list prefix wrong result"
	}
	if OraclePolicy.lss_violated(res.stats.allocs + res.stats.reallocs + res.stats.requested_bytes != 0) {
		crash "ZST list prefix allocated: ${Str.inspect(res.stats)}"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list prefix")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys, count, rule } = input
	if keys.len() > 40 {
		return Fuzz.reject
	}
	k = count.to_u64()
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		views!(keys, k, rule, shape, ListHoProbe.u64, 0, |x| x, ListHoProbe.heap_none)
		views!(keys, k, rule, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text)
		views!(keys, k, rule, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts)
		zst!(keys, k, rule, shape)
		ListHoProbe.settled!(base, || "views of a ${ListHoProbe.name(shape)} list")
	}
	early_exit!(keys, rule)
	ListHoProbe.settled!(base, || "poisoned prefixes")
	n = keys.len()
	if k == 0 {
		Star.mark!("zero count")
	} else if k == n {
		Star.mark!("whole length")
	} else if k > n {
		Star.mark!("past the end")
	} else {
		Star.mark!("interior count")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8), U8, U8 -> Fuzz.Example(Input)
example = |name, keys, count, rule| Fuzz.example({ name, revision: "1", make: || { keys, count, rule } })

property = Fuzz.target_with!({
	name: "listHoPrefix",
	generator: { keys: ListHoProbe.small, count: Fuzz.u8_in(0, 48), rule: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], 0, 0),
		example("empty with count", [], 3, 1),
		example("zero count", [1, 2, 3], 0, 2),
		example("singleton", [5], 1, 3),
		example("whole length", ListHoProbe.ramp(8, 3), 8, 4),
		example("past the end", ListHoProbe.ramp(8, 3), 9, 5),
		example("interior", ListHoProbe.ramp(40, 1), 13, 0),
		example("first item stops", [2, 3, 5, 7], 2, 0),
		example("no item stops", [1, 3, 5, 7, 9], 2, 0),
		example("inline and heap", [0, 1, 4, 5, 8, 255, 12, 13], 4, 1),
	],
}).with_goals([
	"zero count",
	"whole length",
	"past the end",
	"interior count",
	"stopped early",
	"mutant:wrong end",
	"mutant:off by one",
	"mutant:copied window",
	"mutant:filtered past stop",
])

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.workload({ name: "drop_first half", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.drop_first(xs.len() // 2), max_growth: Constant }),
	Bench.workload({ name: "take_last half", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.take_last(xs.len() // 2), max_growth: Constant }),
	Bench.workload({ name: "keep_while all", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.keep_while(|x| x == 3), max_growth: Linear }),
])
