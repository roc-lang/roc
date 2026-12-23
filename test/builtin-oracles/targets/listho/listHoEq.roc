app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListHoProbe
import OraclePolicy

## List.is_eq and List.to_hash, and Str.inspect on lists.
##
## Equality is compared with an explicit loop over the items' own `==`, so a
## NaN item makes a list unequal to itself and -0.0 equals 0.0. Both operands
## take every storage shape, and equal contents in different shapes must
## compare equal. Neither call requests anything or releases a retained
## operand.
##
## `Hasher` is opaque, so a hash is observed through a one-key Set whose key
## type compares equal to every other key: `contains` finds the stored key
## exactly when both keys hash alike. The reference feeds the length and
## then each item's own `to_hash`, as Builtin.roc documents. Equal hashes
## agree under every salt; different ones agree on all eight salts with
## probability about 2^-88.
Input : { a : List(U8), b : List(U8), spot : U8, edit : U8 }

Key(a) := { salt : U64, builtin : Bool, items : List(a) }.{
	is_eq : Key(a), Key(a) -> Bool
	is_eq = |_, _| True

	to_hash : Key(a), Hasher -> Hasher
		where [a.to_hash : a, Hasher -> Hasher]
	to_hash = |key, hasher| {
		salted = hasher.write_u64(key.salt)
		if key.builtin {
			key.items.to_hash(salted)
		} else {
			var $h = salted.write_u64(key.items.len())
			var $i = 0
			while $i < key.items.len() {
				$h = (key.items.get($i) ?? crash "hash index").to_hash($h)
				$i = $i + 1
			}
			$h
		}
	}
}

salts : List(U64)
salts = [1, 2, 3, 5, 8, 13, 21, 34]

## Whether the builtin hash of `left` matches the reference hash of `right`
## under every salt. The lookup itself must request nothing.
agree! : List(a), List(a) => Bool where [a.to_hash : a, Hasher -> Hasher]
agree! = |left, right| {
	var $all = True
	for salt in salts {
		set = Set.empty().insert(Key.{ salt, builtin: True, items: left })
		probe = Key.{ salt, builtin: False, items: right }
		found = Star.measure!("hash lookup", || set.contains(probe))
		ListHoProbe.calls!("List.to_hash", 0, found.stats)
		if !found.value {
			$all = False
		}
	}
	$all
}

## Item-by-item equality, independent of List.is_eq.
same : List(a), List(a) -> Bool where [a.is_eq : a, a -> Bool]
same = |left, right| {
	if left.len() != right.len() {
		return False
	}
	var $i = 0
	while $i < left.len() {
		if (left.get($i) ?? crash "same index") != (right.get($i) ?? crash "same index") {
			return False
		}
		$i = $i + 1
	}
	True
}

## Replace the byte at `spot` (modulo the length) with one that differs.
edited : List(U8), U8, U8 -> List(U8)
edited = |keys, spot, edit| {
	if keys.is_empty() {
		return [edit]
	}
	at = spot.to_u64() % keys.len()
	var $out = []
	var $i = 0
	while $i < keys.len() {
		k = keys.get($i) ?? crash "edited index"
		$out = $out.append(if ($i == at) k.plus_wrap(edit % 255 + 1) else k)
		$i = $i + 1
	}
	$out
}

## Compare two shaped operands. Both are consumed, so afterwards only the
## retained aliases are alive, and they must be unchanged.
compare! : List(U8), List(U8), ListHoProbe.Shape, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64) => Bool where [a.is_eq : a, a -> Bool]
compare! = |left, right, shape_l, shape_r, make, pad, heap| {
	expected = same(ListHoProbe.fresh(left, make), ListHoProbe.fresh(right, make))
	snap_l = ListHoProbe.snapshot(left, make, pad, shape_l)
	snap_r = ListHoProbe.snapshot(right, make, pad, shape_r)
	what = "is_eq of a ${ListHoProbe.name(shape_l)} and a ${ListHoProbe.name(shape_r)} list"
	base = Star.live_alloc_count!()
	l_storage = ListHoProbe.owner(left, make, pad, shape_l)
	l_keep = ListHoProbe.alias(l_storage, shape_l)
	l_input = ListHoProbe.view(l_storage, shape_l)
	r_storage = ListHoProbe.owner(right, make, pad, shape_r)
	r_keep = ListHoProbe.alias(r_storage, shape_r)
	r_input = ListHoProbe.view(r_storage, shape_r)
	result = Star.measure!("is_eq", || l_input == r_input)
	now = Star.live_alloc_count!()
	ListHoProbe.calls!(what, 0, result.stats)
	if result.value != expected {
		crash "${what}: ${Str.inspect(result.value)} for ${Str.inspect(left)} and ${Str.inspect(right)}"
	}
	ListHoProbe.live!(base, now, ListHoProbe.kept(l_keep, heap) + ListHoProbe.kept(r_keep, heap), || what)
	if l_keep != snap_l or r_keep != snap_r {
		crash "${what}: a retained operand changed"
	}
	result.value
}

hash! : List(U8), List(U8), ListHoProbe.Shape, ListHoProbe.Shape, (U8, U64 -> a), a => {} where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
hash! = |left, right, shape_l, shape_r, make, pad| {
	l_storage = ListHoProbe.owner(left, make, pad, shape_l)
	l_keep = ListHoProbe.alias(l_storage, shape_l)
	l_input = ListHoProbe.view(l_storage, shape_l)
	r_storage = ListHoProbe.owner(right, make, pad, shape_r)
	r_keep = ListHoProbe.alias(r_storage, shape_r)
	r_input = ListHoProbe.view(r_storage, shape_r)
	if !agree!(l_input, r_input) {
		crash "List.to_hash of a ${ListHoProbe.name(shape_l)} list disagreed with the reference on ${Str.inspect(left)}"
	}
	if l_keep != ListHoProbe.snapshot(left, make, pad, shape_l) or r_keep != ListHoProbe.snapshot(right, make, pad, shape_r) {
		crash "List.to_hash changed a retained operand"
	}
}

family! : Input, ListHoProbe.Shape, (U8, U64 -> a), a, (a -> U64) => {} where [a.is_eq : a, a -> Bool, a.to_hash : a, Hasher -> Hasher]
family! = |{ a, b, spot, edit }, shape, make, pad, heap| {
	other = ListHoProbe.rotate(shape, 1)
	if !compare!(a, a, shape, other, make, pad, heap) {
		crash "a list compared unequal to an equal list"
	}
	changed = edited(a, spot, edit)
	_ = compare!(a, changed, shape, other, make, pad, heap)
	_ = compare!(a, b, shape, ListHoProbe.rotate(shape, 2), make, pad, heap)
	_ = compare!(a, a.append(edit), other, shape, make, pad, heap)
	hash!(a, a, shape, other, make, pad)
	hash!(b, b, ListHoProbe.rotate(shape, 3), shape, make, pad)
}

## Floats whose equality is not reflexive or not bitwise.
specials : U8, U64 -> F64
specials = |k, _| match k % 6 {
	0 => 0.0
	1 => -0.0
	2 => 0.0 / 0.0
	3 => 1.0 / 0.0
	4 => k.to_f64()
	_ => k.to_f64() / 7.0
}

floats! : Input => {}
floats! = |{ a, .. }| {
	xs = ListHoProbe.fresh(a, specials)
	ys = ListHoProbe.fresh(a, specials)
	expected = same(xs, ys)
	has_nan = ListHoProbe.fresh(a, |k, _| k % 6 == 2).contains(True)
	if expected == has_nan {
		crash "the float reference disagrees with NaN semantics"
	}
	if (xs == ys) != expected {
		crash "List.is_eq on floats ignored the items' own equality"
	}
	if has_nan {
		Star.mark!("NaN item")
	}
	zero = (a.len() % 1).to_f64()
	if [zero, zero] != [zero.negate(), zero] {
		crash "List.is_eq compared float bits instead of values"
	}
}

## Str.inspect renders a list as its items' renderings in brackets.
render : List(Str) -> Str
render = |parts| {
	var $out = "["
	var $i = 0
	while $i < parts.len() {
		if $i > 0 {
			$out = $out.concat(", ")
		}
		$out = $out.concat(parts.get($i) ?? crash "render index")
		$i = $i + 1
	}
	$out.concat("]")
}

quoted : U8, U64 -> Str
quoted = |k, i| "\"${ListHoProbe.text(k, i)}\""

inspect! : Input => {}
inspect! = |{ a, .. }| {
	nums = ListHoProbe.fresh(a, ListHoProbe.u64)
	if Str.inspect(nums) != render(ListHoProbe.fresh(a, |k, _| k.to_str())) {
		crash "Str.inspect rendered a list of numbers wrongly"
	}
	texts = ListHoProbe.fresh(a, ListHoProbe.texts)
	expected = render(ListHoProbe.fresh(a, |k, i| render([quoted(k, i), quoted(k // 2 + 1, i)])))
	if Str.inspect(texts) != expected {
		crash "Str.inspect rendered a nested list of text wrongly"
	}
}

witnesses! : Input => {}
witnesses! = |{ a, spot, edit, .. }| {
	changed = edited(a, spot, edit)
	if same(a, changed) {
		crash "an edited item went undetected"
	}
	Star.mark!("mutant:edited item")
	if !a.is_empty() {
		# Comparing only the shared prefix ignores a longer operand.
		if same(a, a.append(edit)) {
			crash "a longer operand went undetected"
		}
		Star.mark!("mutant:prefix only")
		# A hash that drops an item disagrees with the reference.
		if agree!(a.drop_last(1), a) {
			crash "a hash missing an item went undetected"
		}
		Star.mark!("mutant:hash without item")
	}
	if a.len() >= 2 and a.get(0) != a.get(1) {
		swapped = ListHoProbe.fresh(a, |k, i| if (i == 0) (a.get(1) ?? 0).to_u64() else if (i == 1) (a.get(0) ?? 0).to_u64() else k.to_u64())
		if agree!(ListHoProbe.fresh(a, ListHoProbe.u64), swapped) {
			crash "an order-insensitive hash went undetected"
		}
		Star.mark!("mutant:unordered hash")
	}
	# Nested lists hash their own lengths: moving an item between inner
	# lists changes the hash.
	if agree!([[1.U8], []], [[], [1]]) {
		crash "a nested hash without inner lengths went undetected"
	}
	Star.mark!("mutant:flattened nested hash")
}

zst! : Input, ListHoProbe.Shape => {}
zst! = |{ a, b, .. }, shape| {
	shape_b = ListHoProbe.rotate(shape, 1)
	base = Star.live_alloc_count!()
	ls = ListHoProbe.owner(a, ListHoProbe.zst, {}, shape)
	lk = ListHoProbe.alias(ls, shape)
	li = ListHoProbe.view(ls, shape)
	rs = ListHoProbe.owner(b, ListHoProbe.zst, {}, shape_b)
	rk = ListHoProbe.alias(rs, shape_b)
	ri = ListHoProbe.view(rs, shape_b)
	rs_same = ListHoProbe.owner(a, ListHoProbe.zst, {}, shape_b)
	ri_same = ListHoProbe.view(rs_same, shape_b)
	res = Star.measure!(
		"zst eq",
		|| (
			li == ri,
			li == ri_same,
		),
	)
	now = Star.live_alloc_count!()
	(eq_ab, eq_aa) = res.value
	if eq_ab != (a.len() == b.len()) or !eq_aa or !agree!(li, ri_same) or lk != ListHoProbe.snapshot(a, ListHoProbe.zst, {}, shape) or rk != ListHoProbe.snapshot(b, ListHoProbe.zst, {}, shape_b) {
		crash "ZST list eq/to_hash wrong result"
	}
	if OraclePolicy.lss_violated(res.stats.allocs + res.stats.reallocs + res.stats.requested_bytes != 0) {
		crash "ZST list eq/to_hash allocated: ${Str.inspect(res.stats)}"
	}
	ListHoProbe.live!(base, now, 0, || "ZST list eq")
}

test! : Input => Fuzz.Outcome
test! = |input| {
	{ a, b, .. } = input
	if a.len() > 40 or b.len() > 40 {
		return Fuzz.reject
	}
	base = Star.live_alloc_count!()
	for shape in ListHoProbe.shapes {
		family!(input, shape, ListHoProbe.u64, 0, ListHoProbe.heap_none)
		family!(input, shape, ListHoProbe.text, "", ListHoProbe.heap_text)
		family!(input, shape, ListHoProbe.texts, [], ListHoProbe.heap_texts)
		zst!(input, shape)
		ListHoProbe.settled!(base, || "equality and hashing on a ${ListHoProbe.name(shape)} list")
	}
	floats!(input)
	inspect!(input)
	if a.is_empty() {
		Star.mark!("empty")
	}
	if same(a, b) and !a.is_empty() {
		Star.mark!("equal operands")
	}
	if a.len() == b.len() and !same(a, b) {
		Star.mark!("same length, different items")
	}
	witnesses!(input)
	Fuzz.keep
}

example : Str, List(U8), List(U8), U8, U8 -> Fuzz.Example(Input)
example = |name, a, b, spot, edit| Fuzz.example({ name, revision: "1", make: || { a, b, spot, edit } })

property = Fuzz.target_with!({
	name: "listHoEq",
	generator: { a: ListHoProbe.small, b: ListHoProbe.small, spot: Fuzz.u8, edit: Fuzz.u8 }.Fuzz,
	test!,
	show: Str.inspect,
	examples: [
		example("empty", [], [], 0, 0),
		example("equal", [1, 2, 3], [1, 2, 3], 0, 1),
		example("first differs", [1, 2, 3], [9, 2, 3], 0, 1),
		example("last differs", [1, 2, 3], [1, 2, 9], 2, 1),
		example("prefix", [1, 2, 3], [1, 2], 1, 1),
		example("NaN items", [2, 3, 1, 0], [2, 3, 1, 0], 0, 1),
		example("inline and heap", [0, 1, 4, 5, 8, 255], [0, 1, 4, 5, 8, 255], 5, 1),
		example("long", ListHoProbe.ramp(40, 1), ListHoProbe.ramp(40, 1), 39, 200),
	],
}).with_goals([
	"empty",
	"equal operands",
	"same length, different items",
	"NaN item",
	"mutant:edited item",
	"mutant:prefix only",
	"mutant:hash without item",
	"mutant:unordered hash",
	"mutant:flattened nested hash",
])

numbers : U64 -> List(U64)
numbers = |n| List.repeat(3.U64, n)

target = Star.suite([
	property,
	Bench.workload({ name: "is_eq equal", cases: ListHoProbe.sizes, setup: |n| (numbers(n), numbers(n)), run: |(xs, ys)| xs == ys, max_growth: Linear }),
	Bench.workload({ name: "to_hash in a set", cases: ListHoProbe.sizes, setup: |n| (Set.empty().insert(numbers(n)), numbers(n)), run: |(set, probe)| set.contains(probe), max_growth: Linear }),
])
