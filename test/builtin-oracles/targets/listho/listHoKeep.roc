app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe
import OraclePolicy

## List.keep_if, drop_if, count_if, keep_oks and keep_errs.
##
## The reference filters the keys in an explicit loop and builds fresh items.
## keep_if and drop_if mutate a uniquely owned, non-slice input in place and
## request nothing. Any other input whose items are all kept comes back as it
## is, also with no request. Otherwise they request one buffer. keep_oks and
## keep_errs reuse an owned input under List.map's layout rule and request at
## most one buffer otherwise, and none when nothing is kept. A rejected item of
## an owned input is released during the call.
Input : { keys : List(U8), rule : U8 }

## Mode 0 keeps nothing, mode 1 keeps everything, others keep multiples.
keeps : U8, U64 -> Bool
keeps = |rule, key| {
	mode = (rule % 8).to_u64()
	if mode == 0 {
		False
	} else if mode == 1 {
		True
	} else {
		key % mode == 0
	}
}

## The keys of the items for which `pass` holds, in order.
select : List(U8), (U8, U64 -> a), (a -> U64), (U64 -> Bool) -> List(U8)
select = |keys, make, key, pass| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		k = keys.get($i) ?? crash "select index"
		if pass(key(make(k, $i))) {
			$out = $out.append(k)
		}
		$i = $i + 1
	}
	$out
}

count : List(U8), (U8, U64 -> a), (a -> U64), (U64 -> Bool) -> U64
count = |keys, make, key, pass| select(keys, make, key, pass).len()

## Every result that filters out at least one item gets a new buffer unless
## the input is owned. A result that keeps every item may be the input.
filter_limit : ListHoProbe.Shape, Bool -> U64
filter_limit = |shape, all| if (ListHoProbe.owned(shape) or all) 0 else 1

filter! : List(U8), U8, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64) => {} where [a.is_eq : a, a -> Bool]
filter! = |keys, rule, shape, make, pad, key, heap| {
	pass = |k| keeps(rule, k)
	kept = select(keys, make, key, pass)
	dropped = select(keys, make, key, |k| !pass(k))
	all_kept = kept.len() == keys.len()
	none_kept = dropped.len() == keys.len()
	retained = ListHoProbe.retains(shape)
	alias = retained and all_kept
	storage = if (alias) ListHoProbe.borrowed else ListHoProbe.own
	kept_items = ListHoProbe.fresh(kept, make)
	dropped_items = ListHoProbe.fresh(dropped, make)
	pad_heap = if (shape == Slice and !keys.is_empty()) heap(make(253, keys.len() + 1)) + heap(make(255, keys.len() + 2)) else 0
	stats = ListHoProbe.run!({
		label: "keep_if",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.keep_if(|x| pass(key(x))),
		expected: kept_items,
		storage,
		owned: if (retained) 0 else ListHoProbe.heap_sum(kept_items, heap) + (if (all_kept) pad_heap else 0),
		limit: filter_limit(shape, all_kept),
	})
	if ListHoProbe.owned(shape) and !all_kept and !none_kept and stats.allocs == 0 {
		Star.mark!("in place")
	}
	if alias and keys.len() > 0 {
		Star.mark!("shared all kept")
	}
	_ = ListHoProbe.run!({
		label: "drop_if",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.drop_if(|x| pass(key(x))),
		expected: dropped_items,
		storage: if (retained and none_kept) ListHoProbe.borrowed else ListHoProbe.own,
		owned: if (retained) 0 else ListHoProbe.heap_sum(dropped_items, heap) + (if (none_kept) pad_heap else 0),
		limit: filter_limit(shape, none_kept),
	})
	_ = ListHoProbe.run!({
		label: "count_if",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.count_if(|x| pass(key(x))),
		expected: kept.len(),
		storage: ListHoProbe.borrowed,
		owned: 0,
		limit: 0,
	})
	{}
}

oks_limit : ListHoProbe.Shape, U64, Bool -> U64
oks_limit = |shape, kept, reusable| if (kept == 0 or (reusable and ListHoProbe.owned(shape))) 0 else 1

## keep_oks and keep_errs for each family, with interchangeable and
## non-interchangeable outputs.
tries! : List(U8), U8, ListHoProbe.Shape => {}
tries! = |keys, rule, shape| {
	pass = |k| keeps(rule, k)
	retained = ListHoProbe.retains(shape)
	oks = select(keys, ListHoProbe.u64, |x| x, pass)
	errs = select(keys, ListHoProbe.u64, |x| x, |k| !pass(k))
	split = |x| if (pass(x)) Ok(x * 2 + 1) else Err(x + 100)
	_ = ListHoProbe.run!({
		label: "keep_oks U64",
		keys,
		shape,
		make: ListHoProbe.u64,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op: |xs| xs.keep_oks(split),
		expected: ListHoProbe.fresh(oks, |k, _| k.to_u64() * 2 + 1),
		storage: ListHoProbe.own,
		owned: 0,
		limit: oks_limit(shape, oks.len(), True),
	})
	_ = ListHoProbe.run!({
		label: "keep_errs U64",
		keys,
		shape,
		make: ListHoProbe.u64,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op: |xs| xs.keep_errs(split),
		expected: ListHoProbe.fresh(errs, |k, _| k.to_u64() + 100),
		storage: ListHoProbe.own,
		owned: 0,
		limit: oks_limit(shape, errs.len(), True),
	})

	ok_text = select(keys, ListHoProbe.text, ListHoProbe.key_text, pass)
	err_text = select(keys, ListHoProbe.text, ListHoProbe.key_text, |k| !pass(k))
	strings = |s| if (pass(s.count_utf8_bytes())) Ok(s) else Err(s.count_utf8_bytes())
	kept_text = ListHoProbe.fresh(ok_text, ListHoProbe.text)
	_ = ListHoProbe.run!({
		label: "keep_oks Str",
		keys,
		shape,
		make: ListHoProbe.text,
		pad: "",
		heap: ListHoProbe.heap_text,
		op: |xs| xs.keep_oks(strings),
		expected: kept_text,
		storage: ListHoProbe.own,
		owned: if (retained) 0 else ListHoProbe.heap_sum(kept_text, ListHoProbe.heap_text),
		limit: oks_limit(shape, ok_text.len(), True),
	})
	text_ok = ok_text.len()
	if ListHoProbe.owned(shape) and text_ok > 0 and text_ok < keys.len() {
		Star.mark!("reused filtered")
	}
	# A U64 output is narrower than Str, so this one copies.
	_ = ListHoProbe.run!({
		label: "keep_errs Str",
		keys,
		shape,
		make: ListHoProbe.text,
		pad: "",
		heap: ListHoProbe.heap_text,
		op: |xs| xs.keep_errs(strings),
		expected: ListHoProbe.fresh(err_text, |k, _| ListHoProbe.text_len(k)),
		storage: ListHoProbe.own,
		owned: 0,
		limit: oks_limit(shape, err_text.len(), False),
	})

	ok_lists = select(keys, ListHoProbe.texts, ListHoProbe.key_texts, pass)
	err_lists = select(keys, ListHoProbe.texts, ListHoProbe.key_texts, |k| !pass(k))
	lists = |l| if (pass(ListHoProbe.key_texts(l))) Ok(l.get(1) ?? "") else Err(l)
	seconds = ListHoProbe.fresh(ok_lists, |k, i| ListHoProbe.text(k // 2 + 1, i))
	_ = ListHoProbe.run!({
		label: "keep_oks List(Str)",
		keys,
		shape,
		make: ListHoProbe.texts,
		pad: [],
		heap: ListHoProbe.heap_texts,
		op: |xs| xs.keep_oks(lists),
		expected: seconds,
		storage: ListHoProbe.own,
		owned: if (retained) 0 else ListHoProbe.heap_sum(seconds, ListHoProbe.heap_text),
		limit: oks_limit(shape, ok_lists.len(), True),
	})
	whole = ListHoProbe.fresh(err_lists, ListHoProbe.texts)
	_ = ListHoProbe.run!({
		label: "keep_errs List(Str)",
		keys,
		shape,
		make: ListHoProbe.texts,
		pad: [],
		heap: ListHoProbe.heap_texts,
		op: |xs| xs.keep_errs(lists),
		expected: whole,
		storage: ListHoProbe.own,
		owned: if (retained) 0 else ListHoProbe.heap_sum(whole, ListHoProbe.heap_texts),
		limit: oks_limit(shape, err_lists.len(), True),
	})
	{}
}

witnesses! : Input => {}
witnesses! = |{ keys, rule }| {
	pass = |k| keeps(rule, k)
	kept = select(keys, ListHoProbe.u64, |x| x, pass)
	dropped = select(keys, ListHoProbe.u64, |x| x, |k| !pass(k))
	if !kept.is_empty() and !dropped.is_empty() {
		if dropped == kept {
			crash "the complement of the kept items went undetected"
		}
		Star.mark!("mutant:complement")
		if count(keys, ListHoProbe.u64, |x| x, pass) + 1 == kept.len() {
			crash "an off-by-one count went undetected"
		}
		Star.mark!("mutant:count off by one")
		# The first rejected item of an owned input, released only after the
		# call, is one allocation too many right after it.
		texts = ListHoProbe.fresh(keys, ListHoProbe.text)
		dropped_texts = select(keys, ListHoProbe.text, ListHoProbe.key_text, |k| !pass(k))
		heavy = ListHoProbe.heap_sum(ListHoProbe.fresh(dropped_texts, ListHoProbe.text), ListHoProbe.heap_text)
		if heavy > 0 {
			base = Star.live_alloc_count!()
			strings = ListHoProbe.fresh(keys, ListHoProbe.text)
			filtered = Star.measure!("retained control", || strings.keep_if(|s| pass(ListHoProbe.key_text(s))))
			now = Star.live_alloc_count!()
			expected = ListHoProbe.own(filtered.value) + ListHoProbe.heap_sum(filtered.value, ListHoProbe.heap_text)
			if ListHoProbe.balance(base + expected, now) != Leaked or strings != texts {
				crash "rejected items kept alive past the call went undetected"
			}
			Star.mark!("mutant:retained rejects")
		}
	}
	if kept.len() >= 2 and kept.get(0) != kept.get(kept.len() - 1) {
		reversed = ListHoProbe.fresh(kept, |_, i| (kept.get(kept.len() - 1 - i) ?? 0).to_u64())
		if reversed == ListHoProbe.fresh(kept, ListHoProbe.u64) {
			crash "reordered kept items went undetected"
		}
		Star.mark!("mutant:reordered")
	}
	if dropped.is_empty() and !keys.is_empty() {
		# Copying a shared list whose items are all kept exceeds the
		# zero-request ceiling.
		shared = ListHoProbe.fresh(keys, ListHoProbe.u64)
		copy = Star.measure!("copy control", || ListHoProbe.fresh(keys, |_, i| shared.get(i) ?? 0))
		if copy.value != shared or filter_limit(Shared, True) >= copy.stats.allocs + copy.stats.reallocs {
			crash "copying a fully kept shared list went undetected"
		}
		Star.mark!("mutant:copied fully kept list")
	}
}

zst! : List(U8), U8, ListHoProbe.Shape => {}
zst! = |keys, rule, shape| {
	pred = rule % 2 == 0
	n = keys.len()
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	res = Star.measure!(
		"zst keep",
		|| (
			input.keep_if(|{}| pred),
			input.drop_if(|{}| pred),
			input.count_if(|{}| pred),
		),
	)
	now = Star.live_alloc_count!()
	(kept, dropped, counted) = res.value
	expected_kept = if (pred) List.repeat({}, n) else []
	expected_dropped = if (pred) [] else List.repeat({}, n)
	if kept != expected_kept or dropped != expected_dropped or counted != expected_kept.len() or keep != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST list keep/drop/count wrong result"
	}
	if OraclePolicy.lss_violated(res.stats.allocs + res.stats.reallocs + res.stats.requested_bytes != 0) {
		crash "ZST list keep/drop/count allocated: ${Str.inspect(res.stats)}"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list keep")
}

## #14044: provably-unique seamless slice keep_if with refcounted elements.
unique_slice_keep_if! : List(U8), U8 => {}
unique_slice_keep_if! = |keys, rule| {
	n = keys.len() + 3
	var $strs = List.with_capacity(n)
	var $expected = List.with_capacity(n)
	var $i = 0
	while $i < n {
		k = if ($i < keys.len()) (keys.get($i) ?? 0).to_u64() else $i
		word = if keeps(rule, k) {
			"keep"
		} else {
			"drop"
		}
		item = "${word}-slice-elem-${k.to_str()}-${$i.to_str()}-padded-past-24"
		$strs = $strs.append(item)
		if $i >= 1 and keeps(rule, k) {
			$expected = $expected.append(item)
		}
		$i = $i + 1
	}
	backup = $strs.concat([])
	swapped = $strs.drop_first(1).swap(0, 0) ?? []
	kept = swapped.keep_if(|s| s.starts_with("keep"))
	if kept != $expected or backup.len() != n {
		crash "provably-unique seamless slice keep_if wrong result"
	}
	# Also direct sublist without swap.
	var $strs2 = List.with_capacity(n)
	var $j = 0
	while $j < n {
		k = if ($j < keys.len()) (keys.get($j) ?? 0).to_u64() else $j
		word = if (keeps(rule, k)) "keep" else "drop"
		$strs2 = $strs2.append("${word}-slice-elem-${k.to_str()}-${$j.to_str()}-padded-past-24")
		$j = $j + 1
	}
	kept2 = $strs2.sublist({ start: 1, len: n - 1 }).keep_if(|s| s.starts_with("keep"))
	if kept2 != $expected {
		crash "provably-unique direct sublist keep_if wrong result"
	}
	Star.mark!("provably unique slice keep_if")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys, rule } = input
	if keys.len() > 40 {
		return Fuzz.reject
	}
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		filter!(keys, rule, shape, ListHoProbe.u64, 0, |x| x, ListHoProbe.heap_none)
		filter!(keys, rule, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text)
		filter!(keys, rule, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts)
		ListHoProbe.settled!(base, || "filters on a ${ListHoProbe.name(shape)} list")
		tries!(keys, rule, shape)
		ListHoProbe.settled!(base, || "keep_oks and keep_errs on a ${ListHoProbe.name(shape)} list")
		zst!(keys, rule, shape)
		ListHoProbe.settled!(base, || "ZST filters on a ${ListHoProbe.name(shape)} list")
	}
	mode = rule % 8
	if keys.is_empty() {
		Star.mark!("empty")
	} else if mode == 0 {
		Star.mark!("keep none")
	} else if mode == 1 {
		Star.mark!("keep all")
	}
	unique_slice_keep_if!(keys, rule)
	ListHoProbe.settled!(base, || "provably unique slice keep_if")
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8), U8 -> Fuzz.Example(Input)
example = |name, keys, rule| Fuzz.example({ name, revision: "1", make: || { keys, rule } })

property = Fuzz.target_with!({
	name: "listHoKeep",
	generator: { keys: ListHoProbe.small, rule: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], 3),
		example("singleton kept", [6], 3),
		example("singleton dropped", [7], 3),
		example("keep none", ListHoProbe.ramp(9, 3), 0),
		example("keep all", ListHoProbe.ramp(9, 3), 1),
		example("alternate", ListHoProbe.ramp(40, 1), 2),
		example("first dropped", [1, 2, 4, 6, 8], 2),
		example("last dropped", [2, 4, 6, 8, 9], 2),
		example("inline and heap", [0, 1, 4, 5, 8, 255, 12, 13], 4),
	],
}).with_goals(
	[
		"empty",
		"keep none",
		"keep all",
	]
		.concat(OraclePolicy.when_lss(["in place", "reused filtered"], []))
		.concat([
			"shared all kept",
			"provably unique slice keep_if",
			"mutant:complement",
			"mutant:count off by one",
			"mutant:retained rejects",
			"mutant:reordered",
			"mutant:copied fully kept list",
		]),
)

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n).map_with_index(|x, i| x + i)

target = Star.suite([
	property,
	Bench.in_place({ name: "keep_if unique half", cases: ListHoProbe.sizes, setup: numbers, update: |xs| xs.keep_if(|x| x % 2 == 0), max_growth: Linear }),
	Bench.in_place({ name: "drop_if", cases: ListHoProbe.sizes, setup: numbers, update: |xs| xs.drop_if(|x| x % 3 == 0), max_growth: Linear }),
	Bench.in_place({ name: "keep_oks", cases: ListHoProbe.sizes, setup: numbers, update: |xs| xs.keep_oks(|x| if (x % 2 == 0) Ok(x) else Err(x)), max_growth: Linear }),
	Bench.workload({ name: "count_if", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.count_if(|x| x % 2 == 0), max_growth: Linear }),
])
