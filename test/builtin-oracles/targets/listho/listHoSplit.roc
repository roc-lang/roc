app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoPair
import ListHoProbe
import OraclePolicy

## List.split_on, split_if, split_on_list, split_first, split_last and
## chunks_of.
##
## The reference cuts the keys with explicit index loops and builds fresh
## pieces. split_on, split_if and split_on_list build each piece by appending,
## so their requests are bounded by geometric growth: a logarithmic number of
## requests per piece and bytes linear in the input. Each kept item must be
## alive exactly once afterwards, owned by its piece, and every delimiter of an
## unshared input released during the call. split_first and split_last return
## views (List.sublist), so they request nothing; chunks_of requests only the
## outer list and its chunks are views. A view may keep the input's other items
## alive until it is dropped; everything is released once the pieces die.
Input : { keys : List(U8), delim : U8, delims : List(U8), rule : U8, size : U8 }

## Cut the keys wherever `cut` holds at an index, dropping that item.
pieces : List(U8), (U64 -> Bool) -> List(List(U8))
pieces = |keys, cut| {
	var $out = []
	var $current = []
	var $i = 0
	while $i < keys.len() {
		if cut($i) {
			$out = $out.append($current)
			$current = []
		} else {
			$current = $current.append(keys.get($i) ?? crash "pieces index")
		}
		$i = $i + 1
	}
	$out.append($current)
}

## Whether `part` occurs in `keys` at `at`, comparing fresh items.
occurs : List(U8), List(U8), U64, (U8, U64 -> a) -> Bool where [a.is_eq : a, a -> Bool]
occurs = |keys, part, at, make| {
	if at + part.len() > keys.len() {
		return False
	}
	var $j = 0
	while $j < part.len() {
		if make(keys.get(at + $j) ?? crash "occurs keys", 0) != make(part.get($j) ?? crash "occurs part", 0) {
			return False
		}
		$j = $j + 1
	}
	True
}

## Greedy, non-overlapping, left to right. After a match, scanning resumes
## past it; `resume` is how far, which is the delimiter's length.
list_pieces : List(U8), List(U8), (U8, U64 -> a), U64 -> List(List(U8)) where [a.is_eq : a, a -> Bool]
list_pieces = |keys, delims, make, resume| {
	if delims.is_empty() {
		return [keys]
	}
	var $out = []
	var $current = []
	var $i = 0
	while $i < keys.len() {
		if occurs(keys, delims, $i, make) {
			$out = $out.append($current)
			$current = []
			$i = $i + resume
		} else {
			$current = $current.append(keys.get($i) ?? crash "list_pieces index")
			$i = $i + 1
		}
	}
	$out.append($current)
}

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

chunk_keys : List(U8), U64 -> List(List(U8))
chunk_keys = |keys, size| {
	var $out = []
	if size == 0 {
		return $out
	}
	var $start = 0
	while $start < keys.len() {
		$out = $out.append(slice(keys, $start, $start + size))
		$start = $start + size
	}
	$out
}

fresh_all : List(List(U8)), (U8, U64 -> a) -> List(List(a))
fresh_all = |groups, make| {
	var $out = []
	var $i = 0
	while $i < groups.len() {
		$out = $out.append(ListHoProbe.fresh(groups.get($i) ?? crash "fresh_all index", make))
		$i = $i + 1
	}
	$out
}

heap_all : List(List(U8)), (U8, U64 -> a), (a -> U64) -> U64
heap_all = |groups, make, heap| {
	var $total = 0
	var $i = 0
	while $i < groups.len() {
		$total = $total + ListHoProbe.heap_sum(ListHoProbe.fresh(groups.get($i) ?? crash "heap_all index", make), heap)
		$i = $i + 1
	}
	$total
}

## The outer list's buffer and the buffer of each nonempty piece.
piece_storage : List(List(a)) -> U64
piece_storage = |groups| {
	var $total = ListHoProbe.own(groups)
	var $i = 0
	while $i < groups.len() {
		$total = $total + ListHoProbe.own(groups.get($i) ?? crash "piece_storage index")
		$i = $i + 1
	}
	$total
}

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

## Geometric growth of the outer list and of each appended piece.
Budget : { calls : U64, bytes : U64 }

budget : List(List(U8)), U64 -> Budget
budget = |groups, width| {
	p = groups.len()
	var $calls = 2 + 2 * log2_ceil(p + 1)
	var $bytes = 256 + 6 * 24 * p
	var $i = 0
	while $i < p {
		len = (groups.get($i) ?? crash "budget index").len()
		if len > 0 {
			$calls = $calls + 2 + 2 * log2_ceil(len + 1)
			$bytes = $bytes + 64 + 6 * width * len
		}
		$i = $i + 1
	}
	{ calls: $calls, bytes: $bytes }
}

within : Budget, Star.Stats -> Bool
within = |limit, stats| stats.allocs + stats.reallocs <= limit.calls and stats.requested_bytes <= limit.bytes

growth! : Str, Budget, Star.Stats => {}
growth! = |what, limit, stats| {
	if OraclePolicy.lss_violated(!within(limit, stats)) {
		crash "${what} exceeded geometric growth ${Str.inspect(limit)}: ${Str.inspect(stats)}"
	}
}

## Splits that append: the measured requests must fit geometric growth.
appended! : Str, Budget, Star.Stats => {}
appended! = |what, limit, stats| growth!(what, limit, stats)

splits! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64), (a -> U64), U64 => {} where [a.is_eq : a, a -> Bool]
splits! = |input, shape, make, pad, key, heap, width| {
	{ keys, delim, delims, rule, size } = input
	n = keys.len()
	retained = ListHoProbe.retains(shape)
	all_heap = ListHoProbe.heap_sum(ListHoProbe.fresh(keys, make), heap)
	pad_heap = if (shape == Slice and n > 0) heap(make(253, n + 1)) + heap(make(255, n + 2)) else 0
	sought = make(delim, 0)
	on = pieces(keys, |i| make(keys.get(i) ?? 0, i) == sought)
	on_stats = ListHoProbe.run!({
		label: "split_on",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.split_on(sought),
		expected: fresh_all(on, make),
		storage: piece_storage,
		owned: if (retained) 0 else heap_all(on, make, heap),
		limit: budget(on, width).calls,
	})
	appended!("split_on", budget(on, width), on_stats)

	cut = |x| key(x) % (rule % 5 + 2).to_u64() == 0
	by = pieces(keys, |i| cut(make(keys.get(i) ?? 0, i)))
	if_stats = ListHoProbe.run!({
		label: "split_if",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.split_if(cut),
		expected: fresh_all(by, make),
		storage: piece_storage,
		owned: if (retained) 0 else heap_all(by, make, heap),
		limit: budget(by, width).calls,
	})
	appended!("split_if", budget(by, width), if_stats)

	m = (size % 4).to_u64()
	for part in [delims, [], keys.append(delim), slice(keys, n // 3, n // 3 + m), [delim, delim]] {
		groups = list_pieces(keys, part, make, part.len())
		list_stats = ListHoPair.run!({
			label: "split_on_list",
			keys,
			other: part,
			shape,
			make,
			pad,
			heap,
			op: |xs, d| xs.split_on_list(d),
			expected: fresh_all(groups, make),
			storage: if (part.is_empty()) |gs| ListHoProbe.own(gs) + (if (retained) 0 else (gs.get(0) ?? []).capacity().min(1)) else piece_storage,
			owned: if (retained) 0 else if (part.is_empty()) all_heap + pad_heap else heap_all(groups, make, heap),
			slack: 0,
			limit: budget(groups, width).calls,
		})
		if !part.is_empty() {
			appended!("split_on_list", budget(groups, width), list_stats)
		}
	}

	view_storage = |found| match found {
		Ok(p) if !retained => if (p.before.capacity() > 0 or p.after.capacity() > 0) 1 else 0
		_ => 0
	}
	first = pieces(keys, |i| make(keys.get(i) ?? 0, i) == sought)
	match first_index(keys, make, sought) {
		Ok(i) => {
			before = slice(keys, 0, i)
			after = slice(keys, i + 1, n)
			reachable = heap_all([before, after], make, heap)
			first_pads = if (!before.is_empty() or !after.is_empty()) pad_heap else 0
			_ = ListHoProbe.run_within!(
				{
					label: "split_first",
					keys,
					shape,
					make,
					pad,
					heap,
					op: |xs| xs.split_first(sought),
					expected: Ok({ before: ListHoProbe.fresh(before, make), after: ListHoProbe.fresh(after, make) }),
					storage: view_storage,
					owned: if (retained) 0 else reachable + first_pads,
					limit: 0,
				},
				if (retained) 0 else all_heap - reachable,
			)
			j = last_index(keys, make, sought) ?? i
			last_before = slice(keys, 0, j)
			last_after = slice(keys, j + 1, n)
			last_reachable = heap_all([last_before, last_after], make, heap)
			last_pads = if (!last_before.is_empty() or !last_after.is_empty()) pad_heap else 0
			_ = ListHoProbe.run_within!(
				{
					label: "split_last",
					keys,
					shape,
					make,
					pad,
					heap,
					op: |xs| xs.split_last(sought),
					expected: Ok({ before: ListHoProbe.fresh(last_before, make), after: ListHoProbe.fresh(last_after, make) }),
					storage: view_storage,
					owned: if (retained) 0 else last_reachable + last_pads,
					limit: 0,
				},
				if (retained) 0 else all_heap - last_reachable,
			)
			{}
		}
		Err(NotFound) => {
			if first.len() != 1 {
				crash "reference disagreement: no delimiter but ${first.len().to_str()} pieces"
			}
			_ = ListHoProbe.run!({ label: "split_first", keys, shape, make, pad, heap, op: |xs| xs.split_first(sought), expected: Err(NotFound), storage: view_storage, owned: 0, limit: 0 })
			_ = ListHoProbe.run!({ label: "split_last", keys, shape, make, pad, heap, op: |xs| xs.split_last(sought), expected: Err(NotFound), storage: view_storage, owned: 0, limit: 0 })
			{}
		}
	}
	# The splits borrow the delimiter: it stays alive and intact.
	if sought != make(delim, 0) {
		crash "a split changed the delimiter it looked for"
	}

	chunk = (size % 12).to_u64()
	chunks = chunk_keys(keys, chunk)
	holds_input = !retained and !chunks.is_empty()
	_ = ListHoProbe.run!({
		label: "chunks_of",
		keys,
		shape,
		make,
		pad,
		heap,
		op: |xs| xs.chunks_of(chunk),
		expected: fresh_all(chunks, make),
		storage: |cs| ListHoProbe.own(cs) + (if (holds_input) 1 else 0),
		owned: if (holds_input) all_heap + pad_heap else 0,
		limit: if (chunks.is_empty()) 0 else 1,
	})
	{}
}

first_index : List(U8), (U8, U64 -> a), a -> Try(U64, [NotFound]) where [a.is_eq : a, a -> Bool]
first_index = |keys, make, sought| {
	var $i = 0
	while $i < keys.len() {
		if make(keys.get($i) ?? crash "first_index", $i) == sought {
			return Ok($i)
		}
		$i = $i + 1
	}
	Err(NotFound)
}

last_index : List(U8), (U8, U64 -> a), a -> Try(U64, [NotFound]) where [a.is_eq : a, a -> Bool]
last_index = |keys, make, sought| {
	var $i = keys.len()
	while $i > 0 {
		$i = $i - 1
		if make(keys.get($i) ?? crash "last_index", $i) == sought {
			return Ok($i)
		}
	}
	Err(NotFound)
}

## An item whose equality crashes once a split passes the delimiter that
## decides it.
Marked := [Val(U64), Poison].{
	is_eq : Marked, Marked -> Bool
	is_eq = |a, b| match (a, b) {
		(Val(x), Val(y)) => x == y
		_ => crash "a split compared an item past the delimiter that decides it"
	}
}

val : U64 -> Marked
val = |x| Marked.Val(x)

poison : Marked
poison = Marked.Poison

early_exit! : Input => {}
early_exit! = |{ keys, delim, .. }| {
	items = ListHoProbe.fresh(keys, |k, _| val(k.to_u64()))
	sought = val(delim.to_u64())
	forward = items.append(sought).append(poison)
	first = Star.measure!("poisoned split_first", || forward.split_first(sought))
	ListHoProbe.calls!("poisoned split_first", 0, first.stats)
	i = first_index(keys, ListHoProbe.u64, delim.to_u64()) ?? keys.len()
	# The poisoned item sits in `after`; compare its length, not its items.
	match first.value {
		Ok(parts) => {
			after_len = if (i < keys.len()) keys.len() - i + 1 else 1
			if parts.before != ListHoProbe.fresh(slice(keys, 0, i), |k, _| val(k.to_u64())) or parts.after.len() != after_len {
				crash "poisoned split_first split at the wrong place"
			}
		}
		Err(_) => crash "poisoned split_first missed the planted delimiter"
	}
	backward = [poison, sought].concat(items)
	last = Star.measure!("poisoned split_last", || backward.split_last(sought))
	ListHoProbe.calls!("poisoned split_last", 0, last.stats)
	match last.value {
		Ok({ after, .. }) => {
			j = last_index(keys, ListHoProbe.u64, delim.to_u64())
			expected_after = match j {
				Ok(at) => slice(keys, at + 1, keys.len())
				Err(_) => keys
			}
			if after != ListHoProbe.fresh(expected_after, |k, _| val(k.to_u64())) {
				crash "poisoned split_last split at the wrong place"
			}
		}
		Err(_) => crash "poisoned split_last missed the planted delimiter"
	}
	Star.mark!("stopped at the delimiter")
}

witnesses! : Input => {}
witnesses! = |{ keys, delim, delims, size, .. }| {
	n = keys.len()
	on = pieces(keys, |i| keys.get(i) == Ok(delim))
	nonempty = drop_empty(on)
	if nonempty.len() != on.len() {
		if nonempty == on {
			crash "dropped empty pieces went undetected"
		}
		Star.mark!("mutant:dropped empty pieces")
	}
	if on.len() > 1 {
		unsplit = pieces(keys, |_| False)
		if unsplit == on {
			crash "an unsplit list went undetected"
		}
		Star.mark!("mutant:unsplit")
	}
	first = first_index(keys, ListHoProbe.u64, delim.to_u64())
	last = last_index(keys, ListHoProbe.u64, delim.to_u64())
	if first != last {
		Star.mark!("mutant:split at the wrong occurrence")
	}
	part = if (delims.len() >= 2) delims else [delim, delim]
	greedy = list_pieces(keys, part, ListHoProbe.u64, part.len())
	rescan = list_pieces(keys, part, ListHoProbe.u64, 1)
	if greedy != rescan {
		Star.mark!("mutant:overlapping matches")
	}
	chunk = (size % 12).to_u64()
	if chunk > 0 and n % chunk != 0 and n > chunk {
		whole = chunk_keys(slice(keys, 0, n - n % chunk), chunk)
		if whole == chunk_keys(keys, chunk) {
			crash "a dropped short chunk went undetected"
		}
		Star.mark!("mutant:dropped remainder")
	}
	if chunk > 0 and n > chunk {
		# Copying each chunk instead of sharing the input exceeds the single
		# request for the outer list.
		copied = Star.measure!("chunk copy control", || fresh_all(chunk_keys(keys, chunk), |k, _| k.to_u64()))
		if copied.value != fresh_all(chunk_keys(keys, chunk), ListHoProbe.u64) or copied.stats.allocs + copied.stats.reallocs <= 1 {
			crash "copied chunks went undetected"
		}
		Star.mark!("mutant:copied chunks")
	}
	if n >= 32 {
		# Copying the piece before every append is quadratic in bytes.
		slow = Star.measure!("per-item copies", || copy_each(keys))
		if slow.value != ListHoProbe.fresh(keys, ListHoProbe.u64) or within(budget([keys], 8), slow.stats) {
			crash "a copy per appended item went undetected"
		}
		Star.mark!("mutant:copy per append")
	}
}

drop_empty : List(List(U8)) -> List(List(U8))
drop_empty = |groups| {
	var $out = []
	var $i = 0
	while $i < groups.len() {
		g = groups.get($i) ?? crash "drop_empty index"
		if !g.is_empty() {
			$out = $out.append(g)
		}
		$i = $i + 1
	}
	$out
}

## Copy the whole piece before every append, with no spare capacity.
copy_each : List(U8) -> List(U64)
copy_each = |keys| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		out = $out
		copy = ListHoProbe.fresh(ListHoProbe.ramp(out.len(), 0), |_, j| out.get(j) ?? 0).release_excess_capacity()
		$out = copy.append((keys.get($i) ?? 0).to_u64())
		$i = $i + 1
	}
	$out
}

zst! : List(U8), U8, ListHoProbe.Shape => {}
zst! = |keys, size, shape| {
	n = keys.len()
	chunk = (size % 12).to_u64()
	base = Star.live_alloc_count!()
	storage = ListHoProbe.owner(keys, ListHoProbe.zst, {}, shape)
	keep = ListHoProbe.alias(storage, shape)
	input = ListHoProbe.view(storage, shape)
	sf = input.split_first({})
	sl = input.split_last({})
	so = input.split_on({})
	si = input.split_if(|{}| Bool.True)
	sol = input.split_on_list([{}])
	ch = input.chunks_of(chunk)
	now = Star.live_alloc_count!()
	expected_empty_parts = List.repeat([], n + 1)
	expected_sf = if (n == 0) Err(NotFound) else Ok({ before: [], after: List.repeat({}, n - 1) })
	expected_sl = if (n == 0) Err(NotFound) else Ok({ before: List.repeat({}, n - 1), after: [] })
	expected_chunks = chunk_keys(keys, chunk).map(|g| List.repeat({}, g.len()))
	if sf != expected_sf or sl != expected_sl or so != expected_empty_parts or si != expected_empty_parts or sol != expected_empty_parts or ch != expected_chunks or keep != ListHoProbe.snapshot(keys, ListHoProbe.zst, {}, shape) {
		crash "ZST list split wrong result"
	}
	ListHoProbe.live!(base, now, ListHoProbe.own(so) + ListHoProbe.own(si) + ListHoProbe.own(sol) + ListHoProbe.own(ch), || "ZST list split")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ keys, delim, delims, size, .. } = input
	if keys.len() > 40 or delims.len() > 3 {
		return Fuzz.reject
	}
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		splits!(input, shape, ListHoProbe.u64, 0, |x| x, ListHoProbe.heap_none, 8)
		splits!(input, shape, ListHoProbe.text, "", ListHoProbe.key_text, ListHoProbe.heap_text, 24)
		splits!(input, shape, ListHoProbe.texts, [], ListHoProbe.key_texts, ListHoProbe.heap_texts, 24)
		zst!(keys, size, shape)
		ListHoProbe.settled!(base, || "splits of a ${ListHoProbe.name(shape)} list")
	}
	early_exit!(input)
	ListHoProbe.settled!(base, || "poisoned splits")
	on = pieces(keys, |i| keys.get(i) == Ok(delim))
	if keys.is_empty() {
		Star.mark!("empty")
	}
	if on.len() == 1 and !keys.is_empty() {
		Star.mark!("no delimiter")
	}
	if (on.get(0) ?? [1]).is_empty() and keys.len() > 0 {
		Star.mark!("leading delimiter")
	}
	if (on.get(on.len() - 1) ?? [1]).is_empty() and keys.len() > 0 {
		Star.mark!("trailing delimiter")
	}
	if drop_empty(on).len() + 1 < on.len() {
		Star.mark!("several empty pieces")
	}
	if delims.len() >= 2 and list_pieces(keys, delims, ListHoProbe.u64, delims.len()).len() > 1 {
		Star.mark!("delimiter list found")
	}
	chunk = (size % 12).to_u64()
	n = keys.len()
	if chunk == 0 and n > 0 {
		Star.mark!("chunk size zero")
	} else if n > 0 and n % chunk == 0 and n > chunk {
		Star.mark!("exact chunks")
	} else if chunk > n and n > 0 {
		Star.mark!("chunk larger than list")
	}
	witnesses!(input)
	Fuzz.keep
}

## Mostly a small alphabet so that delimiters and runs are common.
narrow : U8 -> U8
narrow = |b| if (b < 192) b % 6 else b

example : Str, List(U8), U8, List(U8), U8 -> Fuzz.Example(Input)
example = |name, keys, delim, delims, size| Fuzz.example({ name, revision: "1", make: || { keys, delim, delims, rule: size, size } })

property = Fuzz.target_with!({
	name: "listHoSplit",
	generator: {
		keys: Fuzz.list(Fuzz.map(Fuzz.u8, narrow), 40),
		delim: Fuzz.map(Fuzz.u8, narrow),
		delims: Fuzz.list(Fuzz.map(Fuzz.u8, narrow), 3),
		rule: Fuzz.u8,
		size: Fuzz.u8,
	}.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], 1, [], 0),
		example("only delimiter", [1], 1, [1], 1),
		example("no delimiter", [2, 3, 4], 1, [5, 6], 2),
		example("delimiters at both ends", [1, 2, 1, 3, 1], 1, [1, 3], 2),
		example("consecutive delimiters", [2, 1, 1, 1, 3], 1, [1, 1], 3),
		example("overlapping delimiter list", [1, 1, 1], 1, [1, 1], 2),
		example("delimiter list longer than list", [1, 2], 1, [1, 2, 3], 3),
		example("exact chunks", ListHoProbe.ramp(12, 1), 2, [3, 4], 4),
		example("chunk larger than list", [3, 4, 5], 4, [4], 11),
		example("chunk size one", [3, 4, 5, 3], 3, [4, 5], 1),
		example("chunk size zero", [3, 1, 4, 1], 1, [4, 1], 12),
		example("inline and heap", [0, 1, 4, 5, 8, 255, 12, 13, 4], 4, [8, 255], 5),
		example("long run", List.repeat(2, 40), 2, [2, 2], 7),
	],
}).with_goals([
	"empty",
	"no delimiter",
	"leading delimiter",
	"trailing delimiter",
	"several empty pieces",
	"delimiter list found",
	"chunk size zero",
	"exact chunks",
	"chunk larger than list",
	"stopped at the delimiter",
	"mutant:dropped empty pieces",
	"mutant:unsplit",
	"mutant:split at the wrong occurrence",
	"mutant:overlapping matches",
	"mutant:dropped remainder",
	"mutant:copied chunks",
	"mutant:copy per append",
])

alternating : U64 -> List(U64)
alternating = |n| ListHoProbe.fresh(ListHoProbe.ramp(n, 1), |k, _| (k % 4).to_u64())

periodic_needle : List(U64)
periodic_needle = List.repeat(1.U64, 32).append(2)

target = Star.suite([
	property,
	Bench.workload({ name: "split_on frequent", cases: ListHoProbe.sizes, setup: alternating, run: |xs| xs.split_on(0), max_growth: Linear }),
	Bench.workload({ name: "split_if rare", cases: ListHoProbe.sizes, setup: alternating, run: |xs| xs.split_if(|x| x == 9), max_growth: Linear }),
	Bench.workload({ name: "split_on_list", cases: ListHoProbe.sizes, setup: alternating, run: |xs| xs.split_on_list([1, 2]), max_growth: Linear }),
	Bench.workload({ name: "split_on_list periodic", cases: ListHoProbe.sizes, setup: |n| List.repeat(1.U64, n), run: |xs| xs.split_on_list(periodic_needle), max_growth: Linear }),
	Bench.workload({ name: "split_last", cases: ListHoProbe.sizes, setup: alternating, run: |xs| xs.split_last(9), max_growth: Linear }),
	Bench.workload({ name: "chunks_of 3", cases: ListHoProbe.sizes, setup: alternating, run: |xs| xs.chunks_of(3), max_growth: Linear }),
])
