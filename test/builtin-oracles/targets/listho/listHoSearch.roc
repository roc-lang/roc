app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoPair
import ListHoProbe
import OraclePolicy

## List.any, all, contains, find_first, find_last, find_first_index,
## find_last_index, starts_with and ends_with.
##
## The reference scans the keys with explicit index loops and compares fresh
## items one at a time. No search may request storage. A found item must be
## alive exactly once after the call: kept by the retained alias, or owned by
## the result alone once an unshared input is released. Every search must
## stop at the item that decides it. An item placed past that point is
## poisoned: the predicate, or the item's equality, crashes if it is reached.
Input : { keys : List(U8), needle : List(U8), rule : U8, probe : U8 }

## Mode 0 never hits; other modes hit multiples of mode + 1.
hits : U8, U64 -> Bool
hits = |rule, key| {
	mode = (rule % 6).to_u64()
	if (mode == 0) False else key % (mode + 1) == 0
}

## Index of the first and last item whose key hits, scanning explicitly.
first_hit : List(U8), (U8, U64 -> a), (a -> U64), (U64 -> Bool) -> Try(U64, [NotFound])
first_hit = |keys, make, key, pass| {
	var $i = 0
	while $i < keys.len() {
		if pass(key(make(keys.get($i) ?? crash "first_hit index", $i))) {
			return Ok($i)
		}
		$i = $i + 1
	}
	Err(NotFound)
}

last_hit : List(U8), (U8, U64 -> a), (a -> U64), (U64 -> Bool) -> Try(U64, [NotFound])
last_hit = |keys, make, key, pass| {
	var $i = keys.len()
	while $i > 0 {
		$i = $i - 1
		if pass(key(make(keys.get($i) ?? crash "last_hit index", $i))) {
			return Ok($i)
		}
	}
	Err(NotFound)
}

item_at : List(U8), (U8, U64 -> a), Try(U64, [NotFound]) -> Try(a, [NotFound])
item_at = |keys, make, index| match index {
	Ok(i) => Ok(make(keys.get(i) ?? crash "item_at index", i))
	Err(NotFound) => Err(NotFound)
}

## Whether `whole` holds `part` at `offset`, comparing fresh items.
holds : List(U8), List(U8), U64, (U8, U64 -> a) -> Bool where [a.is_eq : a, a -> Bool]
holds = |whole, part, offset, make| {
	if offset + part.len() > whole.len() {
		return False
	}
	var $i = 0
	while $i < part.len() {
		w = make(whole.get(offset + $i) ?? crash "holds whole", offset + $i)
		p = make(part.get($i) ?? crash "holds part", $i)
		if w != p {
			return False
		}
		$i = $i + 1
	}
	True
}

prefix_of : List(U8), List(U8), (U8, U64 -> a) -> Bool where [a.is_eq : a, a -> Bool]
prefix_of = |whole, part, make| holds(whole, part, 0, make)

suffix_of : List(U8), List(U8), (U8, U64 -> a) -> Bool where [a.is_eq : a, a -> Bool]
suffix_of = |whole, part, make| part.len() <= whole.len() and holds(whole, part, whole.len() - part.len(), make)

slice : List(U8), U64, U64 -> List(U8)
slice = |keys, start, end| {
	var $out = []
	var $i = start
	while $i < end and $i < keys.len() {
		$out = $out.append(keys.get($i) ?? crash "slice index")
		$i = $i + 1
	}
	$out
}

## Change one key so that its item differs under every element family.
flip : List(U8), U64 -> List(U8)
flip = |keys, at| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		k = keys.get($i) ?? crash "flip index"
		$out = $out.append(if ($i == at) k.bitwise_xor(1) else k)
		$i = $i + 1
	}
	$out
}

## Needles for starts_with and ends_with: the generated one, empty, a real
## prefix and suffix, the whole list, a longer list, and near misses that
## differ at the first or last position.
needles : List(U8), List(U8), U8 -> List(List(U8))
needles = |keys, needle, probe| {
	n = keys.len()
	m = probe.to_u64() % (n + 1)
	front = slice(keys, 0, m)
	back = slice(keys, n - m, n)
	var $out = [needle, [], front, back, keys, keys.append(probe)]
	if m > 0 {
		$out = $out.append(flip(front, 0)).append(flip(front, m - 1)).append(flip(back, 0)).append(flip(back, m - 1))
	}
	$out
}

found_owned : ListHoProbe.Shape, Try(a, [NotFound]), (a -> U64) -> U64
found_owned = |shape, found, heap| match found {
	Ok(item) if !ListHoProbe.retains(shape) => heap(item)
	_ => 0
}

search! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64) => {} where [a.is_eq : a, a -> Bool]
search! = |input, shape, make, pad, key, heap| {
	{ keys, needle, rule, probe } = input
	pass = |k| hits(rule, k)
	first = first_hit(keys, make, key, pass)
	last = last_hit(keys, make, key, pass)
	miss = first_hit(keys, make, key, |k| !pass(k))
	_ = ListHoProbe.run!({ label: "any", keys, shape, make, pad, heap, op: |xs| xs.any(|x| pass(key(x))), expected: first.is_ok(), storage: ListHoProbe.borrowed, owned: 0, limit: 0 })
	_ = ListHoProbe.run!({ label: "all", keys, shape, make, pad, heap, op: |xs| xs.all(|x| pass(key(x))), expected: miss.is_err(), storage: ListHoProbe.borrowed, owned: 0, limit: 0 })
	sought = make(probe, 0)
	present = first_hit(keys, make, |x| if (x == sought) 1 else 0, |k| k == 1).is_ok()
	_ = ListHoProbe.run!({ label: "contains", keys, shape, make, pad, heap, op: |xs| xs.contains(sought), expected: present, storage: ListHoProbe.borrowed, owned: 0, limit: 0 })
	# contains borrows the item it looks for: it stays alive and intact.
	if sought != make(probe, 0) {
		crash "contains changed the item it looked for"
	}
	_ = ListHoProbe.run!({ label: "find_first_index", keys, shape, make, pad, heap, op: |xs| xs.find_first_index(|x| pass(key(x))), expected: first, storage: ListHoProbe.borrowed, owned: 0, limit: 0 })
	_ = ListHoProbe.run!({ label: "find_last_index", keys, shape, make, pad, heap, op: |xs| xs.find_last_index(|x| pass(key(x))), expected: last, storage: ListHoProbe.borrowed, owned: 0, limit: 0 })
	found_first = item_at(keys, make, first)
	_ = ListHoProbe.run!({
		label: "find_first",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.find_first(|x| pass(key(x))),
		expected: found_first,
		storage: ListHoProbe.borrowed,
		owned: found_owned(shape, found_first, heap),
		limit: 0,
	})
	found_last = item_at(keys, make, last)
	_ = ListHoProbe.run!({
		label: "find_last",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.find_last(|x| pass(key(x))),
		expected: found_last,
		storage: ListHoProbe.borrowed,
		owned: found_owned(shape, found_last, heap),
		limit: 0,
	})
	for part in needles(keys, needle, probe) {
		_ = ListHoPair.run!({ label: "starts_with", keys, other: part, shape, make, pad, heap, op: |xs, p| xs.starts_with(p), expected: prefix_of(keys, part, make), storage: ListHoProbe.borrowed, owned: 0, slack: 0, limit: 0 })
		_ = ListHoPair.run!({ label: "ends_with", keys, other: part, shape, make, pad, heap, op: |xs, p| xs.ends_with(p), expected: suffix_of(keys, part, make), storage: ListHoProbe.borrowed, owned: 0, slack: 0, limit: 0 })
	}
}

## An item whose equality and predicate crash once a search passes the item
## that decides it.
Marked := [Val(U64), Poison].{
	is_eq : Marked, Marked -> Bool
	is_eq = |a, b| match (a, b) {
		(Val(x), Val(y)) => x == y
		_ => crash "a search compared an item past the one that decides it"
	}
}

val : U64 -> Marked
val = |x| Marked.Val(x)

poison : Marked
poison = Marked.Poison

marked : List(U8) -> List(Marked)
marked = |keys| ListHoProbe.fresh(keys, |k, _| val(k.to_u64()))

test_marked : U8, Marked -> Bool
test_marked = |rule, item| match item {
	Val(x) => hits(rule, x)
	Poison => crash "a search called its predicate past the item that decides it"
}

zero! : Str, Star.Stats => {}
zero! = |what, stats| ListHoProbe.calls!(what, 0, stats)

early_exit! : Input => {}
early_exit! = |{ keys, rule, probe, .. }| {
	mode = (rule % 6).to_u64()
	n = keys.len()
	pass = |k| hits(rule, k)
	if mode > 0 {
		hit = val(mode + 1)
		first = first_hit(keys, ListHoProbe.u64, |x| x, pass)
		last = last_hit(keys, ListHoProbe.u64, |x| x, pass)
		forward = marked(keys).append(hit).append(poison)
		found = Star.measure!("poisoned find_first", || forward.find_first(|x| test_marked(rule, x)))
		zero!("poisoned find_first", found.stats)
		if found.value != Ok(
			match first {
				Ok(i) => val((keys.get(i) ?? 0).to_u64())
				Err(_) => hit
			},
		) {
			crash "poisoned find_first found the wrong item"
		}
		index = Star.measure!("poisoned find_first_index", || forward.find_first_index(|x| test_marked(rule, x)))
		zero!("poisoned find_first_index", index.stats)
		if index.value != Ok(first ?? n) {
			crash "poisoned find_first_index found the wrong index"
		}
		if !forward.any(|x| test_marked(rule, x)) {
			crash "poisoned any missed the planted hit"
		}
		backward = [poison, hit].concat(marked(keys))
		found_last = Star.measure!("poisoned find_last", || backward.find_last(|x| test_marked(rule, x)))
		zero!("poisoned find_last", found_last.stats)
		if found_last.value != Ok(
			match last {
				Ok(i) => val((keys.get(i) ?? 0).to_u64())
				Err(_) => hit
			},
		) {
			crash "poisoned find_last found the wrong item"
		}
		last_index = backward.find_last_index(|x| test_marked(rule, x))
		expected_index = match last {
			Ok(i) => i + 2
			Err(_) => 1
		}
		if last_index != Ok(expected_index) {
			crash "poisoned find_last_index found the wrong index"
		}
		Star.mark!("stopped at a hit")
	}
	# Any key that misses makes `all` stop there; 1 misses in every mode.
	missing = marked(keys).append(val(1)).append(poison)
	if missing.all(|x| test_marked(rule, x)) {
		crash "poisoned all accepted a missing item"
	}
	sought = val(probe.to_u64())
	if !marked(keys).append(sought).append(poison).contains(sought) {
		crash "poisoned contains missed the planted item"
	}
	m = probe.to_u64() % (n + 1)
	if !marked(keys).append(poison).starts_with(marked(slice(keys, 0, m))) {
		crash "poisoned starts_with rejected a real prefix"
	}
	if ![poison].concat(marked(keys)).ends_with(marked(slice(keys, n - m, n))) {
		crash "poisoned ends_with rejected a real suffix"
	}
}

witnesses! : Input => {}
witnesses! = |{ keys, rule, probe, .. }| {
	pass = |k| hits(rule, k)
	first = first_hit(keys, ListHoProbe.u64, |x| x, pass)
	last = last_hit(keys, ListHoProbe.u64, |x| x, pass)
	if first != last {
		# Scanning from the wrong end gives the other hit.
		Star.mark!("mutant:wrong end")
	}
	match first {
		Ok(i) => {
			if Ok(i + 1) == first {
				crash "an off-by-one index went undetected"
			}
			Star.mark!("mutant:index off by one")
		}
		Err(_) => {}
	}
	any = first.is_ok()
	all = first_hit(keys, ListHoProbe.u64, |x| x, |k| !pass(k)).is_err()
	if any != all {
		Star.mark!("mutant:any as all")
	}
	n = keys.len()
	m = probe.to_u64() % (n + 1)
	front = slice(keys, 0, m)
	if prefix_of(keys, front, ListHoProbe.u64) != suffix_of(keys, front, ListHoProbe.u64) {
		Star.mark!("mutant:prefix as suffix")
	}
	if n > 0 {
		# Copying the haystack before searching exceeds the zero-request
		# ceiling.
		items = ListHoProbe.fresh(keys, ListHoProbe.u64)
		copied = Star.measure!("copy control", || ListHoProbe.fresh(keys, |_, i| items.get(i) ?? 0).any(|x| pass(x)))
		if copied.value != any or copied.stats.allocs + copied.stats.reallocs == 0 {
			crash "a copied haystack went undetected"
		}
		Star.mark!("mutant:copied haystack")
	}
	heavy = first_hit(keys, ListHoProbe.text, ListHoProbe.key_text, |k| k >= 24)
	if heavy.is_ok() {
		# A found item of an unshared input whose other items stay alive is
		# more than the found item alone.
		texts = ListHoProbe.fresh(keys, ListHoProbe.text)
		base = Star.live_alloc_count!()
		strings = ListHoProbe.fresh(keys, ListHoProbe.text)
		found = Star.measure!("retained control", || strings.find_first(|s| s.count_utf8_bytes() >= 24))
		alone = found_owned(Unique, found.value, ListHoProbe.heap_text)
		now = Star.live_alloc_count!()
		if ListHoProbe.balance(base + alone, now) != Leaked or strings != texts or keys.is_empty() {
			crash "items kept alive past the search went undetected"
		}
		Star.mark!("mutant:retained haystack")
	}
}

zst! : Input, ListHoProbe.Shape => {}
zst! = |{ keys, needle, rule, .. }, shape| {
	hit = rule % 2 == 0
	n = keys.len()
	m = needle.len()
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	pat_storage = ListHoProbe.owner(needle, ListHoProbe.zst, {}, ListHoProbe.rotate(shape, 1))
	pat = ListHoProbe.view(pat_storage, ListHoProbe.rotate(shape, 1))
	res = Star.measure!(
		"zst search",
		|| (
			input.all(|{}| hit),
			input.any(|{}| hit),
			input.contains({}),
			input.find_first(|{}| hit),
			input.find_first_index(|{}| hit),
			input.find_last(|{}| hit),
			input.find_last_index(|{}| hit),
			input.starts_with(pat),
			input.ends_with(pat),
		),
	)
	now = Star.live_alloc_count!()
	(is_all, is_any, has_item, f1, fi1, f2, fi2, sw, ew) = res.value
	ok_all = if (n == 0) True else hit
	ok_any = n > 0 and hit
	ok_has = n > 0
	ok_f1 = if (ok_any) Ok({}) else Err(NotFound)
	ok_fi1 = if (ok_any) Ok(0) else Err(NotFound)
	ok_fi2 = if (ok_any) Ok(n - 1) else Err(NotFound)
	ok_sub = m <= n
	if is_all != ok_all or is_any != ok_any or has_item != ok_has or f1 != ok_f1 or fi1 != ok_fi1 or f2 != ok_f1 or fi2 != ok_fi2 or sw != ok_sub or ew != ok_sub or keep != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST list search wrong result"
	}
	if OraclePolicy.lss_violated(res.stats.allocs + res.stats.reallocs + res.stats.requested_bytes != 0) {
		crash "ZST list search allocated: ${Str.inspect(res.stats)}"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list search")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.keys.len() > 40 or input.needle.len() > 6 {
		return Fuzz.reject
	}
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		search!(input, shape, ListHoProbe.u64, 0, |x| x, ListHoProbe.heap_none)
		search!(input, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text)
		search!(input, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts)
		zst!(input, shape)
		ListHoProbe.settled!(base, || "searches of a ${ListHoProbe.name(shape)} list")
	}
	early_exit!(input)
	ListHoProbe.settled!(base, || "poisoned searches")
	pass = |k| hits(input.rule, k)
	first = first_hit(input.keys, ListHoProbe.u64, |x| x, pass)
	if input.keys.is_empty() {
		Star.mark!("empty")
	} else if first.is_err() {
		Star.mark!("no hit")
	} else if first == last_hit(input.keys, ListHoProbe.u64, |x| x, pass) {
		Star.mark!("one hit")
	} else {
		Star.mark!("several hits")
	}
	if prefix_of(input.keys, input.needle, ListHoProbe.u64) and !input.needle.is_empty() {
		Star.mark!("generated prefix")
	}
	witnesses!(input)
	Fuzz.keep
}

## Mostly a small alphabet so that hits, prefixes and duplicates are common.
narrow : U8 -> U8
narrow = |b| if (b < 192) b % 12 else b

example : Str, List(U8), List(U8), U8, U8 -> Fuzz.Example(Input)
example = |name, keys, needle, rule, probe| Fuzz.example({ name, revision: "1", make: || { keys, needle, rule, probe } })

property = Fuzz.target_with!({
	name: "listHoSearch",
	generator: {
		keys: Fuzz.list(Fuzz.map(Fuzz.u8, narrow), 40),
		needle: Fuzz.list(Fuzz.map(Fuzz.u8, narrow), 6),
		rule: Fuzz.u8,
		probe: Fuzz.u8,
	}.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], [], 1, 0),
		example("empty with needle", [], [3], 2, 3),
		example("singleton hit", [4], [4], 1, 1),
		example("singleton miss", [5], [6], 1, 5),
		example("never hits", ListHoProbe.ramp(9, 3), [1, 4], 0, 2),
		example("hit at both ends", [2, 3, 5, 7, 4], [2, 3], 1, 3),
		example("hit only first", [2, 3, 5, 7, 9], [3, 5], 1, 4),
		example("hit only last", [1, 3, 5, 7, 8], [7, 8], 1, 2),
		example("equal lists", [1, 2, 3], [1, 2, 3], 2, 3),
		example("longer needle", [1, 2], [1, 2, 3], 2, 2),
		example("inline and heap", [0, 1, 4, 5, 8, 255, 12, 13], [0, 1], 3, 12),
		example("wide", ListHoProbe.ramp(40, 7), ListHoProbe.ramp(6, 7), 4, 40),
	],
}).with_goals([
	"empty",
	"no hit",
	"one hit",
	"several hits",
	"generated prefix",
	"stopped at a hit",
	"mutant:wrong end",
	"mutant:index off by one",
	"mutant:any as all",
	"mutant:prefix as suffix",
	"mutant:copied haystack",
	"mutant:retained haystack",
])

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.workload({ name: "contains miss", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.contains(4), max_growth: Linear }),
	Bench.workload({ name: "find_last at front", cases: ListHoProbe.sizes, setup: |n| [4].concat(numbers(n)), run: |xs| xs.find_last_index(|x| x == 4), max_growth: Linear }),
	Bench.workload({ name: "any miss", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.any(|x| x == 4), max_growth: Linear }),
	Bench.workload({ name: "starts_with equal", cases: ListHoProbe.sizes, setup: |n| (numbers(n), numbers(n)), run: |(xs, ys)| xs.starts_with(ys), max_growth: Linear }),
	Bench.workload({ name: "ends_with equal", cases: ListHoProbe.sizes, setup: |n| (numbers(n), numbers(n)), run: |(xs, ys)| xs.ends_with(ys), max_growth: Linear }),
])
