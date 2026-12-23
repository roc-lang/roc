app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe
import OraclePolicy

## List.map, map_with_index, map2, map3 and map4.
##
## The reference applies the same transform in an explicit loop over freshly
## built items. List.map writes into a uniquely owned, non-slice input when
## the input and output items have the same size, the same allocation
## alignment and the same refcounting (Builtin.roc's list_map_can_reuse and
## layout.Store.listItemsInterchangeableAt). Then it must request nothing
## beyond what the transform allocates. Every other shape and item pair may
## request one buffer. Input items the transform consumes must be released
## during the call, and items it returns must stay alive exactly once.
Input : { a : List(U8), b : List(U8), c : List(U8), d : List(U8) }

## An independent reference: the transform applied to fresh items in order.
table : List(U8), (U8, U64 -> b) -> List(b)
table = |keys, item| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		$out = $out.append(item(keys.get($i) ?? crash "table index", $i))
		$i = $i + 1
	}
	$out
}

shortest : List(U64) -> U64
shortest = |lengths| {
	var $min = lengths.get(0) ?? 0
	var $i = 1
	while $i < lengths.len() {
		len = lengths.get($i) ?? crash "shortest index"
		if len < $min {
			$min = len
		}
		$i = $i + 1
	}
	$min
}

prefix : List(U8), U64 -> List(U8)
prefix = |keys, n| {
	var $out = []
	var $i = 0
	while $i < n and $i < keys.len() {
		$out = $out.append(keys.get($i) ?? crash "prefix index")
		$i = $i + 1
	}
	$out
}

## Copy the whole list before every append, with no spare capacity.
copy_each : List(U8) -> List(U64)
copy_each = |keys| {
	var $out = []
	var $i = 0
	while $i < keys.len() {
		copy = table(ListHoProbe.ramp($out.len(), 0), |_, j| $out.get(j) ?? 0).release_excess_capacity()
		$out = copy.append((keys.get($i) ?? 0).to_u64())
		$i = $i + 1
	}
	$out
}

at : List(U8), U64 -> U8
at = |keys, i| keys.get(i) ?? crash "missing key ${i.to_str()}"

## Appending to an empty list grows geometrically: a logarithmic number of
## requests whose sizes sum to a small multiple of the final buffer.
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

growth_ok : U64, U64, Star.Stats -> Bool
growth_ok = |n, width, stats| stats.allocs + stats.reallocs <= 2 + 2 * log2_ceil(n + 1) and stats.requested_bytes <= 128 + 6 * width * n

growth! : Str, U64, U64, Star.Stats => {}
growth! = |what, n, width, stats| {
	if OraclePolicy.lss_violated(!growth_ok(n, width, stats)) {
		crash "${what} of ${n.to_str()} items exceeded geometric growth: ${Str.inspect(stats)}"
	}
}

reuse_limit : ListHoProbe.Shape, U64 -> U64
reuse_limit = |shape, n| if ListHoProbe.owned(shape) or n == 0 {
	0
} else {
	1
}

copy_limit : U64 -> U64
copy_limit = |n| if n == 0 {
	0
} else {
	1
}

triple : U64 -> U64
triple = |x| x * 3 + 1

grow : Str -> Str
grow = |s| Str.repeat("m", s.count_utf8_bytes() + 5)

wide : U8, U64 -> U128
wide = |k, _| k.to_u128().shl_wrap(64).bitwise_or(k.to_u128() + 7)

## Every element family and output pair for List.map on one shape.
map_shape! : List(U8), ListHoProbe.Shape => {}
map_shape! = |keys, shape| {
	n = keys.len()
	same = ListHoProbe.run!({
		label: "map U64 to U64",
		keys,
		shape,
		make: ListHoProbe.u64,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op: |xs| xs.map(triple),
		expected: table(keys, |k, _| triple(k.to_u64())),
		storage: ListHoProbe.own,
		owned: 0,
		limit: reuse_limit(shape, n),
	})
	if ListHoProbe.owned(shape) and n > 0 and same.allocs == 0 {
		Star.mark!("reused U64")
	}
	_ = ListHoProbe.run!({
		label: "map U64 to U32",
		keys,
		shape,
		make: ListHoProbe.u64,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op: |xs| xs.map(|x| x.to_u32_wrap() * 5),
		expected: table(keys, |k, _| k.to_u32() * 5),
		storage: ListHoProbe.own,
		owned: 0,
		limit: copy_limit(n),
	})
	_ = ListHoProbe.run!({
		label: "map U128 to I128",
		keys,
		shape,
		make: wide,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op: |xs| xs.map(|x| x.to_i128_wrap().minus_wrap(3)),
		expected: table(keys, |k, i| wide(k, i).to_i128_wrap().minus_wrap(3)),
		storage: ListHoProbe.own,
		owned: 0,
		limit: reuse_limit(shape, n),
	})
	# Same size, but the pair's allocation alignment is 8, not 16.
	_ = ListHoProbe.run!({
		label: "map U128 to a pair",
		keys,
		shape,
		make: wide,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op: |xs| xs.map(|x| (x.to_u64_wrap(), x.shr_zf_wrap(64).to_u64_wrap())),
		expected: table(keys, |k, _| (k.to_u64() + 7, k.to_u64())),
		storage: ListHoProbe.own,
		owned: 0,
		limit: copy_limit(n),
	})
	grown = table(keys, |k, i| grow(ListHoProbe.text(k, i)))
	grown_heap = ListHoProbe.heap_sum(grown, ListHoProbe.heap_text)
	text = ListHoProbe.run!({
		label: "map Str to Str",
		keys,
		shape,
		make: ListHoProbe.text,
		pad: "",
		heap: ListHoProbe.heap_text,
		op: |xs| xs.map(grow),
		expected: grown,
		storage: ListHoProbe.own,
		owned: grown_heap,
		limit: grown_heap + reuse_limit(shape, n),
	})
	if ListHoProbe.owned(shape) and n > 0 and text.allocs == grown_heap {
		Star.mark!("reused Str")
	}
	_ = ListHoProbe.run!({
		label: "map Str to U64",
		keys,
		shape,
		make: ListHoProbe.text,
		pad: "",
		heap: ListHoProbe.heap_text,
		op: |xs| xs.map(Str.count_utf8_bytes),
		expected: table(keys, |k, _| ListHoProbe.text_len(k)),
		storage: ListHoProbe.own,
		owned: 0,
		limit: copy_limit(n),
	})
	# A list of text and text have one layout, so this may reuse too. The
	# first string and each item's buffer are released during the call.
	seconds = table(keys, |k, i| ListHoProbe.text(k // 2 + 1, i))
	_ = ListHoProbe.run!({
		label: "map List(Str) to Str",
		keys,
		shape,
		make: ListHoProbe.texts,
		pad: [],
		heap: ListHoProbe.heap_texts,
		op: |xs| xs.map(|l| l.get(1) ?? ""),
		expected: seconds,
		storage: ListHoProbe.own,
		owned: if ListHoProbe.retains(shape) {
			0
		} else {
			ListHoProbe.heap_sum(seconds, ListHoProbe.heap_text)
		},
		limit: reuse_limit(shape, n),
	})
	swapped = table(keys, |k, i| [ListHoProbe.text(k // 2 + 1, i), ListHoProbe.text(k, i)])
	strings = ListHoProbe.heap_sum(swapped, ListHoProbe.heap_texts) - n
	_ = ListHoProbe.run!({
		label: "map List(Str) to List(Str)",
		keys,
		shape,
		make: ListHoProbe.texts,
		pad: [],
		heap: ListHoProbe.heap_texts,
		op: |xs| xs.map(|l| [l.get(1) ?? "", l.get(0) ?? ""]),
		expected: swapped,
		storage: ListHoProbe.own,
		owned: n + (
			if ListHoProbe.retains(shape) {
				0
			} else {
				strings
			}
		),
		limit: n + reuse_limit(shape, n),
	})
	{}
}

## map_with_index never reuses its input today, but a ceiling of one buffer
## permits it.
indexed_shape! : List(U8), ListHoProbe.Shape => {}
indexed_shape! = |keys, shape| {
	n = keys.len()
	_ = ListHoProbe.run!({
		label: "map_with_index U64",
		keys,
		shape,
		make: ListHoProbe.u64,
		pad: 0,
		heap: ListHoProbe.heap_none,
		op: |xs| xs.map_with_index(|x, i| x * 5 + i * 7),
		expected: table(keys, |k, i| k.to_u64() * 5 + i * 7),
		storage: ListHoProbe.own,
		owned: 0,
		limit: copy_limit(n),
	})
	stretched = table(keys, |k, i| Str.repeat("w", ListHoProbe.text_len(k) + i % 3))
	stretched_heap = ListHoProbe.heap_sum(stretched, ListHoProbe.heap_text)
	_ = ListHoProbe.run!({
		label: "map_with_index Str",
		keys,
		shape,
		make: ListHoProbe.text,
		pad: "",
		heap: ListHoProbe.heap_text,
		op: |xs| xs.map_with_index(|s, i| Str.repeat("w", s.count_utf8_bytes() + i % 3)),
		expected: stretched,
		storage: ListHoProbe.own,
		owned: stretched_heap,
		limit: stretched_heap + copy_limit(n),
	})
	# The transform keeps both strings of each item and drops its buffer.
	paired = table(keys, |k, i| (i, ListHoProbe.text(k, i)))
	_ = ListHoProbe.run!({
		label: "map_with_index List(Str)",
		keys,
		shape,
		make: ListHoProbe.texts,
		pad: [],
		heap: ListHoProbe.heap_texts,
		op: |xs| xs.map_with_index(|l, i| (i, l.get(0) ?? "")),
		expected: paired,
		storage: ListHoProbe.own,
		owned: if ListHoProbe.retains(shape) {
			0
		} else {
			ListHoProbe.heap_sum(paired, |(_, s)| ListHoProbe.heap_text(s))
		},
		limit: copy_limit(n),
	})
	{}
}

## The zipped maps over operands of different shapes and lengths.
zip! : Input, ListHoProbe.Shape => {}
zip! = |input, shape| {
	{ a, b, c, d } = input
	shape_b = ListHoProbe.rotate(shape, 1)
	shape_c = ListHoProbe.rotate(shape, 2)
	shape_d = ListHoProbe.rotate(shape, 3)
	n2 = shortest([a.len(), b.len()])
	n3 = shortest([a.len(), b.len(), c.len()])
	n4 = shortest([a.len(), b.len(), c.len(), d.len()])
	what = "zip with ${ListHoProbe.name(shape)} first operand"

	expect_b = ListHoProbe.snapshot(b, ListHoProbe.text, "", shape_b)
	expect_c = ListHoProbe.snapshot(c, ListHoProbe.texts, [], shape_c)
	expect_d = ListHoProbe.snapshot(d, ListHoProbe.u64, 0, shape_d)

	expected2 = table(prefix(a, n2), |k, i| k.to_u64() * 1000 + ListHoProbe.text_len(at(b, i)))
	base2 = Star.live_alloc_count!()
	xs_storage = ListHoProbe.owner(a, ListHoProbe.u64, 0, shape)
	xs_keep = ListHoProbe.alias(xs_storage, shape)
	xs_input = ListHoProbe.view(xs_storage, shape)
	ys_storage = ListHoProbe.owner(b, ListHoProbe.text, "", shape_b)
	ys_keep = ListHoProbe.alias(ys_storage, shape_b)
	ys_input = ListHoProbe.view(ys_storage, shape_b)
	two = Star.measure!("map2", || xs_input.map2(ys_input, |x, s| x * 1000 + s.count_utf8_bytes()))
	now2 = Star.live_alloc_count!()
	growth!("map2", n2, 8, two.stats)
	if two.value != expected2 {
		crash "${what}: map2 returned the wrong items"
	}
	ListHoProbe.live!(
		base2,
		now2,
		ListHoProbe.kept(xs_keep, ListHoProbe.heap_none) + ListHoProbe.kept(ys_keep, ListHoProbe.heap_text) + ListHoProbe.own(two.value),
		|| "${what}: map2",
	)
	if ys_keep != expect_b {
		crash "${what}: map2 changed a retained operand"
	}

	# map3 keeps each text and drops each list of text.
	expected3 = table(prefix(a, n3), |k, i| (ListHoProbe.text(at(b, i), i), k.to_u64() + ListHoProbe.text_len(at(c, i))))
	base3 = Star.live_alloc_count!()
	p_storage = ListHoProbe.owner(a, ListHoProbe.u64, 0, shape)
	p_keep = ListHoProbe.alias(p_storage, shape)
	p_input = ListHoProbe.view(p_storage, shape)
	q_storage = ListHoProbe.owner(b, ListHoProbe.text, "", shape_b)
	q_keep = ListHoProbe.alias(q_storage, shape_b)
	q_input = ListHoProbe.view(q_storage, shape_b)
	r_storage = ListHoProbe.owner(c, ListHoProbe.texts, [], shape_c)
	r_keep = ListHoProbe.alias(r_storage, shape_c)
	r_input = ListHoProbe.view(r_storage, shape_c)
	three = Star.measure!("map3", || p_input.map3(q_input, r_input, |x, s, l| (s, x + ListHoProbe.key_texts(l))))
	now3 = Star.live_alloc_count!()
	growth!("map3", n3, 32, three.stats)
	if three.value != expected3 {
		crash "${what}: map3 returned the wrong items"
	}
	texts_kept = if (ListHoProbe.retains(shape_b)) 0 else ListHoProbe.heap_sum(expected3, |(s, _)| ListHoProbe.heap_text(s))
	ListHoProbe.live!(
		base3,
		now3,
		ListHoProbe.kept(p_keep, ListHoProbe.heap_none)
			+ ListHoProbe.kept(q_keep, ListHoProbe.heap_text)
			+ ListHoProbe.kept(r_keep, ListHoProbe.heap_texts)
			+ texts_kept
			+ ListHoProbe.own(three.value),
		|| "${what}: map3",
	)
	if q_keep != expect_b or r_keep != expect_c {
		crash "${what}: map3 changed a retained operand"
	}

	expected4 = table(prefix(a, n4), |k, i| k.to_u64() + 3 * ListHoProbe.text_len(at(b, i)) + 5 * ListHoProbe.text_len(at(c, i)) + 7 * at(d, i).to_u64())
	base4 = Star.live_alloc_count!()
	e_storage = ListHoProbe.owner(a, ListHoProbe.u64, 0, shape)
	e_keep = ListHoProbe.alias(e_storage, shape)
	e_input = ListHoProbe.view(e_storage, shape)
	f_storage = ListHoProbe.owner(b, ListHoProbe.text, "", shape_b)
	f_keep = ListHoProbe.alias(f_storage, shape_b)
	f_input = ListHoProbe.view(f_storage, shape_b)
	g_storage = ListHoProbe.owner(c, ListHoProbe.texts, [], shape_c)
	g_keep = ListHoProbe.alias(g_storage, shape_c)
	g_input = ListHoProbe.view(g_storage, shape_c)
	h_storage = ListHoProbe.owner(d, ListHoProbe.u64, 0, shape_d)
	h_keep = ListHoProbe.alias(h_storage, shape_d)
	h_input = ListHoProbe.view(h_storage, shape_d)
	four = Star.measure!("map4", || e_input.map4(f_input, g_input, h_input, |w, s, l, z| w + 3 * s.count_utf8_bytes() + 5 * ListHoProbe.key_texts(l) + 7 * z))
	now4 = Star.live_alloc_count!()
	growth!("map4", n4, 8, four.stats)
	if four.value != expected4 {
		crash "${what}: map4 returned the wrong items"
	}
	ListHoProbe.live!(
		base4,
		now4,
		ListHoProbe.kept(e_keep, ListHoProbe.heap_none)
			+ ListHoProbe.kept(f_keep, ListHoProbe.heap_text)
			+ ListHoProbe.kept(g_keep, ListHoProbe.heap_texts)
			+ ListHoProbe.kept(h_keep, ListHoProbe.heap_none)
			+ ListHoProbe.own(four.value),
		|| "${what}: map4",
	)
	if f_keep != expect_b or g_keep != expect_c or h_keep != expect_d {
		crash "${what}: map4 changed a retained operand"
	}
	if n4 < a.len() and n4 < b.len() + c.len() + d.len() {
		Star.mark!("unequal lengths")
	}
}

## Each witness applies a realistic defect to a copy of a correct result and
## requires the same checks to reject it.
witnesses! : Input => {}
witnesses! = |input| {
	{ a, b, .. } = input
	n = a.len()
	expected = table(a, |k, _| triple(k.to_u64()))
	if n >= 2 and a.get(0) != a.get(n - 1) {
		reversed = table(a, |_, i| triple(at(a, n - 1 - i).to_u64()))
		if reversed == expected {
			crash "a reversed map went undetected"
		}
		Star.mark!("mutant:reversed")
	}
	if n >= 1 {
		if expected.drop_last(1) == expected {
			crash "a dropped last item went undetected"
		}
		Star.mark!("mutant:dropped last")
		shifted = table(a, |k, i| k.to_u64() * 5 + (i + 1) * 7)
		if shifted == table(a, |k, i| k.to_u64() * 5 + i * 7) {
			crash "an off-by-one index went undetected"
		}
		Star.mark!("mutant:index off by one")

		# Copying a uniquely owned input instead of reusing it exceeds the
		# zero-request ceiling.
		unique = ListHoProbe.fresh(a, ListHoProbe.u64)
		copied = Star.measure!("copy control", || table(a, |_, i| triple(unique.get(i) ?? 0)))
		if copied.value != expected or reuse_limit(Unique, n) >= copied.stats.allocs + copied.stats.reallocs {
			crash "a copy instead of in-place reuse went undetected"
		}
		Star.mark!("mutant:copied unique input")

		# An item that outlives the call is one allocation too many. The key
		# depends on the input, so nothing here is a compile-time constant.
		k = (a.len() * 4 + 1).to_u8_wrap()
		base = Star.live_alloc_count!()
		strings = ListHoProbe.fresh([k], ListHoProbe.text)
		lengths = Star.measure!("retained control", || strings.map(Str.count_utf8_bytes))
		retained = Star.live_alloc_count!()
		if ListHoProbe.balance(base + 1, retained) != Leaked or lengths.value != [ListHoProbe.text_len(k)] or strings != ListHoProbe.fresh([k], ListHoProbe.text) {
			crash "an item kept alive past the call went undetected: ${retained.to_i64_wrap().minus_wrap(base.to_i64_wrap()).to_str()} alive"
		}
		Star.mark!("mutant:retained item")
	}
	m = shortest([a.len(), b.len()])
	if a.len() != b.len() {
		# Zipping to the longer operand pads or repeats items.
		padded = table(
			if a.len() > b.len() {
				a
			} else {
				b
			},
			|k, _| k.to_u64(),
		)
		if padded.len() == m {
			crash "zipping to the longer operand went undetected"
		}
		Star.mark!("mutant:longest zip")
	}
	if m >= 32 {
		# One buffer per appended item, as a copy per append would request.
		slow = Star.measure!("per-item copies", || copy_each(prefix(a, m)))
		if slow.value != table(prefix(a, m), |k, _| k.to_u64()) or growth_ok(m, 8, slow.stats) {
			crash "a copy per appended item went undetected"
		}
		Star.mark!("mutant:copy per append")
	}
}

zst! : Input, ListHoProbe.Shape => {}
zst! = |{ a, b, c, d }, shape| {
	shape_b = ListHoProbe.rotate(shape, 1)
	shape_c = ListHoProbe.rotate(shape, 2)
	shape_d = ListHoProbe.rotate(shape, 3)
	n = a.len()
	n2 = n.min(b.len())
	n3 = n2.min(c.len())
	n4 = n3.min(d.len())
	base = Star.live_alloc_count!()
	s1 = ListHoProbe.owner(a, ListHoProbe.zst, {}, shape)
	k1 = ListHoProbe.alias(s1, shape)
	i1 = ListHoProbe.view(s1, shape)
	s2 = ListHoProbe.owner(b, ListHoProbe.zst, {}, shape_b)
	i2 = ListHoProbe.view(s2, shape_b)
	s3 = ListHoProbe.owner(c, ListHoProbe.zst, {}, shape_c)
	i3 = ListHoProbe.view(s3, shape_c)
	s4 = ListHoProbe.owner(d, ListHoProbe.zst, {}, shape_d)
	i4 = ListHoProbe.view(s4, shape_d)
	mapped = Star.measure!(
		"zst map",
		|| (
			i1.map(|{}| {}),
			i1.map_with_index(|{}, _| {}),
			i1.map2(i2, |{}, {}| {}),
			i1.map3(i2, i3, |{}, {}, {}| {}),
			i1.map4(i2, i3, i4, |{}, {}, {}, {}| {}),
		),
	)
	now = Star.live_alloc_count!()
	(m1, mi, m2, m3, m4) = mapped.value
	if m1 != List.repeat({}, n) or mi != List.repeat({}, n) or m2 != List.repeat({}, n2) or m3 != List.repeat({}, n3) or m4 != List.repeat({}, n4) or k1 != ListHoProbe.snapshot(a, ListHoProbe.zst, {}, shape) {
		crash "ZST list map wrong result"
	}
	if OraclePolicy.lss_violated(mapped.stats.allocs + mapped.stats.reallocs + mapped.stats.requested_bytes != 0) {
		crash "ZST list map allocated: ${Str.inspect(mapped.stats)}"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list map")
}

## #13391: closure-element reuse in List.map where the output tag holds a
## closure captured elsewhere in the program.
UiCell : [Text(Str), Button(Str, ({} -> Str))]

ui_cell : { label : Str, n : U64 } -> UiCell
ui_cell = |row| Text(row.label)

ui_said : UiCell -> Str
ui_said = |each| match each {
	Text(text) => text
	Button(label, press) => "${label}: ${press({})}"
}

## #13896: polymorphic List(a -> a) mapping on empty and non-empty lists.
wrap_fns : List((a -> a)), a -> List((a -> a))
wrap_fns = |fs, v| fs.map(|f| |_| f(v))

closure_map_checks! : List(U8) => {}
closure_map_checks! = |keys| {
	rows = keys.map_with_index(|k, i| { label: "cell-${k.to_str()}-${i.to_str()}-padded-past-24", n: i }).keep_if(|r| r.n > 0)
	count_str = keys.len().to_str()
	cells = rows.map(ui_cell).concat([Button("args", |{}| "pressed-${count_str}")])
	said = cells.map(ui_said)
	expected = rows.map(|r| r.label).append("args: pressed-${count_str}")
	if said != expected {
		crash "closure element reuse map failed"
	}
	Star.mark!("closure element reuse")

	seed = keys.len().to_i64_wrap()
	empty_fns : List((I64 -> I64))
	empty_fns = []
	if !wrap_fns(empty_fns, seed).is_empty() {
		crash "wrap_fns on empty list failed"
	}
	nonempty_fns = wrap_fns([|x| x + 1, |x| x * 2], seed)
	if nonempty_fns.map(|f| f(0)) != [seed + 1, seed * 2] {
		crash "wrap_fns on non-empty list failed"
	}
	Star.mark!("fn list map")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ a, b, c, d } = input
	if a.len() > 40 or b.len() > 40 or c.len() > 40 or d.len() > 40 {
		return Fuzz.reject
	}
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		map_shape!(a, shape)
		ListHoProbe.settled!(base, || "map on a ${ListHoProbe.name(shape)} list")
		indexed_shape!(a, shape)
		ListHoProbe.settled!(base, || "map_with_index on a ${ListHoProbe.name(shape)} list")
		zip!(input, shape)
		ListHoProbe.settled!(base, || "zipped maps on a ${ListHoProbe.name(shape)} list")
		zst!(input, shape)
		ListHoProbe.settled!(base, || "ZST map on a ${ListHoProbe.name(shape)} list")
	}
	if a.is_empty() {
		Star.mark!("empty")
	}
	if a.len() == 1 {
		Star.mark!("singleton")
	}
	if ListHoProbe.heap_sum(ListHoProbe.fresh(a, ListHoProbe.text), ListHoProbe.heap_text) > 0 {
		Star.mark!("heap items")
	}
	closure_map_checks!(a)
	ListHoProbe.settled!(base, || "closure map checks")
	witnesses!(input)
	Fuzz.keep
}

example : Str, Input -> Fuzz.Example(Input)
example = |name, input| Fuzz.example({ name, revision: "1", make: || input })

examples : List(Fuzz.Example(Input))
examples = [
	example("all empty", { a: [], b: [], c: [], d: [] }),
	example("singleton", { a: [5], b: [9], c: [2], d: [7] }),
	example("inline and heap text", { a: [0, 1, 4, 5, 8, 255], b: [3, 0, 7, 12, 4, 6], c: [1, 2, 3], d: [9, 9, 9, 9] }),
	example("empty second operand", { a: [1, 2, 3], b: [], c: [1], d: [1] }),
	example("longest first", { a: ListHoProbe.ramp(40, 3), b: ListHoProbe.ramp(33, 5), c: ListHoProbe.ramp(32, 7), d: ListHoProbe.ramp(31, 11) }),
	example("longest last", { a: ListHoProbe.ramp(8, 1), b: ListHoProbe.ramp(9, 2), c: ListHoProbe.ramp(10, 3), d: ListHoProbe.ramp(40, 4) }),
	example("all equal", { a: List.repeat(4, 9), b: List.repeat(4, 9), c: List.repeat(4, 9), d: List.repeat(4, 9) }),
]

property = Fuzz.target_with!({
	name: "listHoMap",
	generator: { a: ListHoProbe.small, b: ListHoProbe.small, c: ListHoProbe.small, d: ListHoProbe.small }.Fuzz,
	test!,
	show: Str.inspect,
	examples,
}).with_goals(
	[
		"empty",
		"singleton",
		"heap items",
	]
		.concat(OraclePolicy.when_lss(["reused U64", "reused Str"], []))
		.concat([
			"unequal lengths",
			"closure element reuse",
			"fn list map",
			"mutant:reversed",
			"mutant:dropped last",
			"mutant:index off by one",
			"mutant:copied unique input",
			"mutant:retained item",
			"mutant:longest zip",
			"mutant:copy per append",
		]),
)

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.in_place({ name: "map unique in place", cases: ListHoProbe.sizes, setup: numbers, update: |xs| xs.map(triple), max_growth: Linear }),
	Bench.workload({
		name: "map shared copy",
		cases: ListHoProbe.sizes,
		setup: |n| {
			xs = numbers(n)
			(xs, xs)
		},
		run: |(xs, _)| xs.map(|x| x.to_u32_wrap()),
		max_growth: Linear,
	}),
	Bench.workload({ name: "map_with_index", cases: ListHoProbe.sizes, setup: numbers, run: |xs| xs.map_with_index(|x, i| x + i), max_growth: Linear }),
	Bench.workload({ name: "map2", cases: ListHoProbe.sizes, setup: |n| (numbers(n), numbers(n)), run: |(xs, ys)| xs.map2(ys, |x, y| x + y), max_growth: Linear }),
	Bench.workload({ name: "map4", cases: ListHoProbe.sizes, setup: |n| (numbers(n), numbers(n)), run: |(xs, ys)| xs.map4(ys, xs, ys, |w, x, y, z| w + x + y + z), max_growth: Linear }),
])
