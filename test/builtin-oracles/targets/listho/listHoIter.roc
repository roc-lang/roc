app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe
import OraclePolicy

## List.iter, List.iter_rev and List.from_iter, with the conversions that
## dispatch to them: Iter.collect into a List and Iter.stream with
## Stream.collect!.
##
## A manual walk with Iter.next compares every step with an explicit index
## into freshly built items: the item, the remaining-length hint before the
## step (List iterators know their exact length) and a repeated Done at the
## end. iter_rev walks the list in place and builds no reversed copy, so a
## walk in either direction stays within the forward walk's budget.
## from_iter reserves once from an exact or overestimating hint and never
## grows; without a hint it grows geometrically. Iterating never changes the
## source, and the collected items are alive exactly once afterwards.
Input : { keys : List(U8), rule : U8, extra : U8 }

Verdict : [Correct, WrongItem(U64), WrongHint(U64), TooShort, TooLong]

## Walk `iterator` step by step against `expected`, in order.
walk : Iter(a), List(a) -> Verdict where [a.is_eq : a, a -> Bool]
walk = |iterator, expected| {
	n = expected.len()
	var $rest = iterator
	var $k = 0
	while Bool.True {
		if Iter.len_if_known($rest) != Ok(n - $k) {
			return WrongHint($k)
		}
		match Iter.next($rest) {
			One({ item, rest }) => {
				if $k >= n {
					return TooLong
				}
				if item != (expected.get($k) ?? crash "walk index") {
					return WrongItem($k)
				}
				$k = $k + 1
				$rest = rest
			}
			Skip({ rest }) => {
				$rest = rest
			}
			Done => break
		}
	}
	if $k < n {
		return TooShort
	}
	match Iter.next($rest) {
		Done => Correct
		_ => TooLong
	}
}

reversed : List(a) -> List(a)
reversed = |items| {
	var $out = []
	var $i = items.len()
	while $i > 0 {
		$i = $i - 1
		$out = $out.append(items.get($i) ?? crash "reversed index")
	}
	$out
}

## Walking a list's iterator reads the list in place and requests nothing.
walk_ok : U64, Star.Stats -> Bool
walk_ok = |_, stats| stats.allocs + stats.reallocs == 0

## A known length gives one reservation of exactly that many items, plus
## the refcount header, and no growth.
collect_ok : U64, U64, Star.Stats -> Bool
collect_ok = |n, width, stats| stats.reallocs == 0 and stats.allocs <= 1 and stats.requested_bytes <= width * n + 16

log2_ceil : U64 -> U64
log2_ceil = |n| {
	var $bits = 0
	var $power = 1
	while $power < n {
		$power = $power * 2
		$bits = $bits + 1
	}
	$bits
}

grow_ok : U64, U64, Star.Stats -> Bool
grow_ok = |n, width, stats| stats.allocs + stats.reallocs <= 2 * n + 4 + 2 * log2_ceil(n + 1) and stats.requested_bytes <= 96 * n + 6 * width * n + 256

judge! : Str, Verdict => {}
judge! = |what, verdict| {
	if verdict != Correct {
		crash "${what}: ${Str.inspect(verdict)}"
	}
}

budget! : Str, Bool, Star.Stats => {}
budget! = |what, ok, stats| {
	if OraclePolicy.lss_violated(!ok) {
		crash "${what} exceeded its budget: ${Str.inspect(stats)}"
	}
}

family! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), U64 => {} where [a.is_eq : a, a -> Bool]
family! = |{ keys, rule, extra }, shape, make, pad, heap, width| {
	n = keys.len()
	items = ListHoProbe.fresh(keys, make)
	backwards = reversed(items)
	what = "a ${ListHoProbe.name(shape)} list of ${n.to_str()}"
	retained = ListHoProbe.retains(shape)

	# Walks borrow the list; afterwards it is unchanged.
	walked = ListHoProbe.build(keys, make, pad, shape)
	forward = Star.measure!("iter walk", || walk(walked.input.iter(), items))
	judge!("iter over ${what}", forward.value)
	budget!("iter walk over ${what}", walk_ok(n, forward.stats), forward.stats)
	back = Star.measure!("iter_rev walk", || walk(walked.input.iter_rev(), backwards))
	judge!("iter_rev over ${what}", back.value)
	budget!("iter_rev walk over ${what}", walk_ok(n, back.stats), back.stats)
	if walked.input != items {
		crash "walking ${what} changed it"
	}

	collect! = |label, op, expected, ok| {
		snap = ListHoProbe.snapshot(keys, make, pad, shape)
		base = Star.live_alloc_count!()
		storage = ListHoProbe.owner(keys, make, pad, shape)
		keep = ListHoProbe.alias(storage, shape)
		input = ListHoProbe.view(storage, shape)
		result = Star.measure!(label, || op(input))
		now = Star.live_alloc_count!()
		if result.value != expected {
			crash "${label} over ${what}: wrong items"
		}
		budget!("${label} over ${what}", ok(result.stats), result.stats)
		owned = if (retained) 0 else ListHoProbe.heap_sum(expected, heap)
		ListHoProbe.live!(base, now, ListHoProbe.kept(keep, heap) + ListHoProbe.own(result.value) + owned, || "${label} over ${what}")
		if keep != snap {
			crash "${label} over ${what}: the retained alias changed"
		}
		result.value
	}
	exact = |stats| collect_ok(n, width, stats)
	copied = collect!("from_iter", |xs| List.from_iter(xs.iter()), items, exact)
	if copied.capacity() != n {
		crash "from_iter over ${what} reserved ${copied.capacity().to_str()} items for a known length"
	}
	_ = collect!("from_iter of iter_rev", |xs| List.from_iter(xs.iter_rev()), backwards, exact)
	_ = collect!("Iter.collect", |xs| xs.iter().collect(), items, exact)
	_ = collect!("Stream.collect!", |xs| xs.iter().stream().collect!(), items, exact)

	# List.cycle: empty list yields Ok(0) and Done; non-empty repeats lazily with Unknown length.
	if n == 0 {
		if Iter.len_if_known(walked.input.cycle()) != Ok(0) {
			crash "cycle over empty ${what}: wrong hint"
		}
		_ = collect!("cycle empty", |xs| List.from_iter(xs.cycle()), [], exact)
	} else {
		if Iter.len_if_known(walked.input.cycle()) != Err(Unknown) {
			crash "cycle over ${what}: expected Unknown hint"
		}
		cycle_len = 2 * n + 1
		var $cycled_expected = List.with_capacity(cycle_len)
		var $ci = 0
		while $ci < cycle_len {
			$cycled_expected = $cycled_expected.append(items.get($ci % n) ?? crash "cycle index")
			$ci = $ci + 1
		}
		cycled_snap = ListHoProbe.snapshot(keys, make, pad, shape)
		c_base = Star.live_alloc_count!()
		c_storage = ListHoProbe.owner(keys, make, pad, shape)
		c_keep = ListHoProbe.alias(c_storage, shape)
		c_input = ListHoProbe.view(c_storage, shape)
		c_res = Star.measure!("cycle", || List.from_iter(c_input.cycle().take_first(cycle_len)))
		c_now = Star.live_alloc_count!()
		if c_res.value != $cycled_expected {
			crash "cycle over ${what}: wrong items"
		}
		budget!("cycle over ${what}", grow_ok(cycle_len, width, c_res.stats), c_res.stats)
		c_owned = if (retained) 0 else ListHoProbe.heap_sum(items, heap)
		ListHoProbe.live!(c_base, c_now, ListHoProbe.kept(c_keep, heap) + ListHoProbe.own(c_res.value) + c_owned, || "cycle over ${what}")
		if c_keep != cycled_snap {
			crash "cycle over ${what}: the retained alias changed"
		}
	}

	# keep_if hides the length, so collection grows.
	pass = |x| (heap(x) + rule.to_u64()) % 2 == 0
	kept = items.keep_if(pass)
	_ = collect!("from_iter without a hint", |xs| List.from_iter(xs.iter().keep_if(pass)), kept, |stats| grow_ok(n, width, stats))

	# A custom iterator that promises more items than it yields reserves
	# its promise once and never grows.
	promise = n + extra.to_u64()
	over = Iter.custom(0, Ok(promise), |i| if (i < n) Ok((items.get(i) ?? crash "custom index", i + 1)) else Err(NoMore))
	loose = Star.measure!("overestimated hint", || List.from_iter(over))
	if loose.value != items or OraclePolicy.lss_violated(loose.stats.reallocs != 0) or loose.value.capacity() < promise {
		crash "from_iter over an overestimating hint for ${what}: ${Str.inspect(loose.stats)}"
	}
	if extra > 0 and n > 0 {
		Star.mark!("overestimated hint")
	}
	{}
}

witnesses! : Input => {}
witnesses! = |{ keys, extra, .. }| {
	items = ListHoProbe.fresh(keys, ListHoProbe.u64)
	n = items.len()
	if n >= 1 {
		if walk(items.drop_first(1).iter(), items) == Correct {
			crash "a skipped first item went undetected"
		}
		Star.mark!("mutant:skipped first")
	}
	# A length hint off by one item at the start.
	if walk(items.iter(), items.append(extra.to_u64())) != WrongHint(0) {
		crash "a wrong remaining-length hint went undetected"
	}
	Star.mark!("mutant:wrong hint")
	if n >= 2 and items != reversed(items) {
		if walk(items.iter(), reversed(items)) == Correct {
			crash "a forward walk in place of iter_rev went undetected"
		}
		Star.mark!("mutant:wrong direction")
	}
	# Growing one item at a time from an empty list ignores the hint. Its
	# first buffer already holds 8 items, so the defect shows only when that
	# capacity differs from the length.
	grown = Star.measure!("growth control", || items.iter().fold([], |acc, x| acc.append(x)))
	if n > 8 and grown.value.capacity() != n {
		if grown.value != items or collect_ok(n, 8, grown.stats) {
			crash "collection that ignores the known length went undetected: ${Str.inspect(grown.stats)}"
		}
		Star.mark!("mutant:ignored hint")
	}
}

zst! : List(U8), ListHoProbe.Shape => {}
zst! = |keys, shape| {
	n = keys.len()
	items = List.repeat({}, n)
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	res = Star.measure!(
		"zst iter",
		|| {
			a = List.from_iter(input.iter())
			b = List.from_iter(input.iter_rev())
			c = input.iter().collect()
			d = input.iter().stream().collect!()
			e = if (n == 0) List.from_iter(input.cycle()) else List.from_iter(input.cycle().take_first(2 * n + 1))
			(a, b, c, d, e)
		},
	)
	now = Star.live_alloc_count!()
	(a, b, c, d, e) = res.value
	expected_cycle = List.repeat({}, if (n == 0) 0 else 2 * n + 1)
	if a != items or b != items or c != items or d != items or e != expected_cycle or keep != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST list iteration wrong result"
	}
	if OraclePolicy.lss_violated(res.stats.allocs + res.stats.reallocs + res.stats.requested_bytes != 0) {
		crash "ZST list iteration allocated: ${Str.inspect(res.stats)}"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list iteration")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys, .. } = input
	if keys.len() > 40 {
		return Fuzz.reject
	}
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		family!(input, shape, ListHoProbe.u64, 0, ListHoProbe.heap_none, 8)
		family!(input, shape, ListHoProbe.text, "", ListHoProbe.heap_text, 24)
		family!(input, shape, ListHoProbe.texts, [], ListHoProbe.heap_texts, 24)
		zst!(keys, shape)
		ListHoProbe.settled!(base, || "iteration over a ${ListHoProbe.name(shape)} list")
	}
	if keys.is_empty() {
		Star.mark!("empty")
	} else if keys.len() == 1 {
		Star.mark!("singleton")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8), U8, U8 -> Fuzz.Example(Input)
example = |name, keys, rule, extra| Fuzz.example({ name, revision: "1", make: || { keys, rule, extra } })

property = Fuzz.target_with!({
	name: "listHoIter",
	generator: { keys: ListHoProbe.small, rule: Fuzz.u8, extra: Fuzz.u8_in(0, 16) }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], 0, 0),
		example("empty with a promise", [], 0, 5),
		example("singleton", [7], 1, 0),
		example("palindrome", [1, 2, 3, 2, 1], 2, 1),
		example("inline and heap", [0, 1, 4, 5, 8, 255, 12, 13], 1, 3),
		example("long", ListHoProbe.ramp(40, 7), 4, 16),
	],
}).with_goals([
	"empty",
	"singleton",
	"overestimated hint",
	"mutant:skipped first",
	"mutant:wrong hint",
	"mutant:wrong direction",
	"mutant:ignored hint",
])

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.workload({ name: "from_iter of iter", cases: ListHoProbe.sizes, setup: numbers, run: |xs| List.from_iter(xs.iter()), max_growth: Linear }),
	Bench.workload({ name: "from_iter of iter_rev", cases: ListHoProbe.sizes, setup: numbers, run: |xs| List.from_iter(xs.iter_rev()), max_growth: Linear }),
	Bench.workload({ name: "walk iter_rev", cases: ListHoProbe.sizes, setup: |n| { xs: numbers(n), rev: reversed(numbers(n)) }, run: |{ xs, rev }| walk(xs.iter_rev(), rev), max_growth: Linear }),
])
