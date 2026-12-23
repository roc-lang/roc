app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListMut
import OraclePolicy

## Point writes and reads: `List.set`, `replace`, `update` and `swap`, which
## write in place when the list is unique, and `get`, `subscript`,
## `get_wrap`, `first` and `last`, which never allocate. Each step
## materializes the model in one storage shape, measures only the operation,
## and checks the result against a reference built from `sublist` and
## `concat`, any retained reference against its snapshot, and the
## allocation balance against the ownership contract in `ListMut`.
Op : [
	Set(ListMut.Pos, U64),
	Replace(ListMut.Pos, U64),
	Update(ListMut.Pos, U64),
	Swap(ListMut.Pos, ListMut.Pos),
	SwapThenSet(ListMut.Pos, ListMut.Pos, ListMut.Pos, U64),
	Get(ListMut.Pos),
	Subscript(ListMut.Pos),
	GetWrap(ListMut.Pos),
	First,
	Last,
]

Step : { shape : ListMut.Shape, op : Op }

Case : { values : List(U64), steps : List(Step) }

op_gen : Fuzz.Generator(Op)
op_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 9)
	{ value: pos, state: state2 } = ListMut.pos_gen(state1)
	{ value: other, state: state3 } = ListMut.pos_gen(state2)
	{ value: v, state: state4 } = state3.u64_in_inclusive_range(100, 199)
	{ value: third, state: state5 } = ListMut.pos_gen(state4)
	op = match kind {
		0 => Set(pos, v)
		1 => Replace(pos, v)
		2 => Update(pos, v)
		3 => Swap(pos, other)
		4 => Get(pos)
		5 => Subscript(pos)
		6 => GetWrap(pos)
		7 => First
		8 => Last
		_ => SwapThenSet(pos, other, third, v)
	}
	{ value: op, state: state5 }
}

case_gen : Fuzz.Generator(Case)
case_gen = {
	values: ListMut.values_gen,
	steps: Fuzz.list(Fuzz.map2(ListMut.shape_gen, op_gen, |shape, op| { shape, op }), 6),
}.Fuzz

## The model after a point write at `index`.
written : List(U64), U64, U64 -> List(U64)
written = |values, index, v| ListMut.take(values, index).concat([v]).concat(ListMut.skip(values, index + 1))

swapped : List(U64), U64, U64 -> List(U64)
swapped = |values, i, j| {
	a = ListMut.at_or_crash(values, i)
	b = ListMut.at_or_crash(values, j)
	written(written(values, i, b), j, a)
}

## A unique input writes in place; an aliased one may make one copy.
write_calls : ListMut.Info -> U64
write_calls = |info| if (info.storage == Aliased) 1 else 0

item_ok : a, U64, ListMut.Kind(a) -> Bool where [a.is_eq : a, a -> Bool]
item_ok = |item, v, kind| item == (kind.make)(v)

step! : Step, List(U64), List(a), ListMut.Kind(a) => ListMut.Next(a) where [a.is_eq : a, a -> Bool]
step! = |{ shape, op }, values, carried, kind| {
	{ list, keep, keep_values, info } = ListMut.prepare(shape, values, carried, kind)
	Star.mark!(ListMut.shape_goal(shape))
	n = values.len()
	next = match op {
		Set(pos, v) => {
			i = ListMut.resolve(pos, n)
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!("set", || list.set(i, fresh))
			if i < n {
				result = value ?? crash "set rejected an index inside the list"
				expected = written(values, i, v)
				old = ListMut.at_or_crash(values, i)
				contract = { calls: write_calls(info), released: (kind.weight)(old), discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "set", stats)
				ListMut.check_content(result, expected, kind, "set")
				ListMut.footprint_mutants!(info, contract, stats)
				Star.mark!("set ok")
				if (kind.weight)(old) > 1 and info.storage != Aliased {
					Star.mark!("nested release")
				}
				if n >= 2 and ListMut.differ(kind, ListMut.at_or_crash(values, (i + 1) % n), v) {
					# The value written next to the right index.
					if ListMut.content(result, written(values, (i + 1) % n, v), kind) != WrongItem {
						crash "a write to the neighbouring index went undetected"
					}
					Star.mark!("mutant:neighbour write")
				}
				{ values: expected, list: result }
			} else {
				if value.is_ok() {
					crash "set accepted an index past the end"
				}
				ListMut.require(ListMut.footprint_for_policy(info, ListMut.rejected(values, kind, (kind.weight)(v)), stats), "set out of bounds", stats)
				Star.mark!("set out of bounds")
				{ values, list: ListMut.build(values, kind, 0) }
			}
		}
		Replace(pos, v) => {
			i = ListMut.resolve(pos, n)
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!("replace", || list.replace(i, fresh))
			if i < n {
				{ list: result, prev } = value ?? crash "replace rejected an index inside the list"
				expected = written(values, i, v)
				old = ListMut.at_or_crash(values, i)
				# The displaced element moves to `prev`: nothing is released.
				contract = { calls: write_calls(info), released: 0, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "replace", stats)
				ListMut.check_content(result, expected, kind, "replace")
				if !item_ok(prev, old, kind) {
					crash "replace returned the wrong previous element"
				}
				Star.mark!("replace ok")
				if ListMut.differ(kind, old, v) {
					if item_ok((kind.make)(v), old, kind) {
						crash "replace returning the new element as prev went undetected"
					}
					Star.mark!("mutant:new as prev")
				}
				{ values: expected, list: result }
			} else {
				if value.is_ok() {
					crash "replace accepted an index past the end"
				}
				ListMut.require(ListMut.footprint_for_policy(info, ListMut.rejected(values, kind, (kind.weight)(v)), stats), "replace out of bounds", stats)
				Star.mark!("replace out of bounds")
				{ values, list: ListMut.build(values, kind, 0) }
			}
		}
		Update(pos, v) => {
			i = ListMut.resolve(pos, n)
			fresh = (kind.make)(v)
			# The function checks it receives the element at the index. The
			# witness outlives the measurement, so comparing with it frees
			# nothing inside it.
			witness = (kind.make)(if (i < n) ListMut.at_or_crash(values, i) else v)
			transform = |item| if (i < n and item == witness) fresh else crash "update applied its function to the wrong element"
			{ value, stats: measured } = Star.measure!("update", || list.update(i, transform))
			# Boxy creates and consumes the capturing transform inside
			# the measurement, in addition to the measurement closure.
			callback = OraclePolicy.when_boxy(1.U64, 0)
			stats = { ..measured, allocs: measured.allocs - callback, deallocs: measured.deallocs - callback }
			ListMut.check_content([witness], [if (i < n) ListMut.at_or_crash(values, i) else v], kind, "update witness")
			if i < n {
				result = value ?? crash "update rejected an index inside the list"
				expected = written(values, i, v)
				old = ListMut.at_or_crash(values, i)
				contract = { calls: write_calls(info), released: (kind.weight)(old), discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "update", stats)
				ListMut.check_content(result, expected, kind, "update")
				Star.mark!("update ok")
				{ values: expected, list: result }
			} else {
				if value.is_ok() {
					crash "update accepted an index past the end"
				}
				ListMut.require(ListMut.footprint_for_policy(info, ListMut.rejected(values, kind, (kind.weight)(v)), stats), "update out of bounds", stats)
				Star.mark!("update out of bounds")
				{ values, list: ListMut.build(values, kind, 0) }
			}
		}
		Swap(p, q) => {
			i = ListMut.resolve(p, n)
			j = ListMut.resolve(q, n)
			{ value, stats } = Star.measure!("swap", || list.swap(i, j))
			if i < n and j < n {
				result = value ?? crash "swap rejected indices inside the list"
				expected = swapped(values, i, j)
				contract = { calls: write_calls(info), released: 0, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "swap", stats)
				ListMut.check_content(result, expected, kind, "swap")
				Star.mark!(if (i == j) "swap same index" else "swap ok")
				if ListMut.differ(kind, ListMut.at_or_crash(values, i), ListMut.at_or_crash(values, j)) {
					# Only the first index written.
					if ListMut.content(result, written(values, i, ListMut.at_or_crash(values, j)), kind) != WrongItem {
						crash "a one-sided swap went undetected"
					}
					Star.mark!("mutant:one-sided swap")
				}
				{ values: expected, list: result }
			} else {
				if value.is_ok() {
					crash "swap accepted an index past the end"
				}
				ListMut.require(ListMut.footprint_for_policy(info, ListMut.rejected(values, kind, 0), stats), "swap out of bounds", stats)
				Star.mark!("swap out of bounds")
				{ values, list: ListMut.build(values, kind, 0) }
			}
		}
		SwapThenSet(p, q, r, v) => {
			# The result of a swap is unique, so the write that follows may
			# happen in place: neither may reach a retained reference, even
			# when the swap itself had nothing to exchange.
			i = ListMut.resolve(p, n)
			j = ListMut.resolve(q, n)
			k = ListMut.resolve(r, n)
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!(
				"swap then set",
				|| match list.swap(i, j) {
					Ok(swapped_list) => swapped_list.set(k, fresh)
					Err(e) => Err(e)
				},
			)
			if i < n and j < n and k < n {
				result = value ?? crash "swap then set rejected indices inside the list"
				between = swapped(values, i, j)
				expected = written(between, k, v)
				contract = { calls: write_calls(info), released: (kind.weight)(ListMut.at_or_crash(between, k)), discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "swap then set", stats)
				ListMut.check_content(result, expected, kind, "swap then set")
				Star.mark!(if (i == j) "swap same index then set" else "swap then set")
				{ values: expected, list: result }
			} else {
				if value.is_ok() {
					crash "swap then set accepted an index past the end"
				}
				swap_calls = if (i < n and j < n) write_calls(info) else 0
				temp_freed = if (info.storage == Aliased) stats.allocs else 0
				ListMut.require(ListMut.footprint_for_policy(info, { ..ListMut.rejected(values, kind, (kind.weight)(v) + temp_freed), calls: swap_calls }, stats), "swap then set out of bounds", stats)
				{ values, list: ListMut.build(values, kind, 0) }
			}
		}
		Get(pos) => {
			i = ListMut.resolve(pos, n)
			{ value, stats } = Star.measure!("get", || list.get(i))
			ListMut.require(ListMut.footprint_for_policy(info, ListMut.read(info), stats), "get", stats)
			match value {
				Ok(item) => {
					if i >= n or !item_ok(item, ListMut.at_or_crash(values, i), kind) {
						crash "get returned the wrong element"
					}
					Star.mark!("get ok")
				}
				Err(OutOfBounds) => {
					if i < n {
						crash "get rejected an index inside the list"
					}
					Star.mark!("get out of bounds")
				}
			}
			ListMut.check_content(list, values, kind, "get")
			{ values, list }
		}
		Subscript(pos) => {
			i = ListMut.resolve(pos, n)
			{ value, stats } = Star.measure!("subscript", || list.subscript(i))
			ListMut.require(ListMut.footprint_for_policy(info, ListMut.read(info), stats), "subscript", stats)
			match value {
				Ok(item) => {
					if i >= n or !item_ok(item, ListMut.at_or_crash(values, i), kind) {
						crash "subscript returned the wrong element"
					}
				}
				Err(OutOfBounds) => {
					if i < n {
						crash "subscript rejected an index inside the list"
					}
				}
			}
			ListMut.check_content(list, values, kind, "subscript")
			{ values, list }
		}
		GetWrap(pos) => {
			i = ListMut.resolve(pos, n)
			{ value, stats } = Star.measure!("get_wrap", || list.get_wrap(i))
			ListMut.require(ListMut.footprint_for_policy(info, ListMut.read(info), stats), "get_wrap", stats)
			match value {
				Ok(item) => {
					if n == 0 or !item_ok(item, ListMut.at_or_crash(values, i % n), kind) {
						crash "get_wrap returned the wrong element"
					}
					Star.mark!(if (i >= n) "get_wrap wrapped" else "get_wrap direct")
					if i >= n and n >= 2 and ListMut.differ(kind, ListMut.at_or_crash(values, i % n), ListMut.at_or_crash(values, n - 1)) {
						# Clamping to the last element instead of wrapping.
						if item_ok(item, ListMut.at_or_crash(values, n - 1), kind) {
							crash "clamping instead of wrapping went undetected"
						}
						Star.mark!("mutant:clamped index")
					}
				}
				Err(ListWasEmpty) => {
					if n != 0 {
						crash "get_wrap rejected a nonempty list"
					}
					Star.mark!("get_wrap empty")
				}
			}
			ListMut.check_content(list, values, kind, "get_wrap")
			{ values, list }
		}
		First => {
			{ value, stats } = Star.measure!("first", || list.first())
			ListMut.require(ListMut.footprint_for_policy(info, ListMut.read(info), stats), "first", stats)
			match value {
				Ok(item) => {
					if n == 0 or !item_ok(item, ListMut.at_or_crash(values, 0), kind) {
						crash "first returned the wrong element"
					}
				}
				Err(ListWasEmpty) => {
					if n != 0 {
						crash "first rejected a nonempty list"
					}
					Star.mark!("first empty")
				}
			}
			ListMut.check_content(list, values, kind, "first")
			{ values, list }
		}
		Last => {
			{ value, stats } = Star.measure!("last", || list.last())
			ListMut.require(ListMut.footprint_for_policy(info, ListMut.read(info), stats), "last", stats)
			match value {
				Ok(item) => {
					if n == 0 or !item_ok(item, ListMut.at_or_crash(values, n - 1), kind) {
						crash "last returned the wrong element"
					}
				}
				Err(ListWasEmpty) => {
					if n != 0 {
						crash "last rejected a nonempty list"
					}
					Star.mark!("last empty")
				}
			}
			ListMut.check_content(list, values, kind, "last")
			{ values, list }
		}
	}
	ListMut.check_keep(keep, keep_values, kind, "retained reference")
	if info.storage == Aliased {
		ListMut.alias_mutant!(keep, keep_values, kind)
	}
	next
}

rodata_u64 : List(U64)
rodata_u64 = [10, 11, 12, 13, 14]

rodata_str : List(Str)
rodata_str = [
	"static-rodata-alpha-longer-than-24",
	"static-rodata-beta-longer-than-24",
	"static-rodata-gamma-longer-than-24",
]

rodata_nested : List(List(Str))
rodata_nested = [
	["static-nested-alpha-longer-than-24"],
	[],
	["static-nested-beta-longer-than-24", "static-nested-gamma-longer-than-24"],
]

rodata_zst : List({})
rodata_zst = [{}, {}, {}]

rodata_single_str : List(Str)
rodata_single_str = ["static-single-str-longer-than-24-bytes"]

static_cap_empty : List(U64)
static_cap_empty = List.with_capacity(12)

static_cap_seeded : List(U64)
static_cap_seeded = List.with_capacity(12).append(10).append(11)

static_cap_str : List(Str)
static_cap_str = List.with_capacity(10).append("static-cap-elem-longer-than-24")

static_rodata_checks! : U64 => {}
static_rodata_checks! = |salt| {
	v = 500 + salt
	s1 = "runtime-rodata-1-longer-than-24-${salt.to_str()}"
	s2 = "runtime-rodata-2-longer-than-24-${salt.to_str()}"

	# Reads on .rodata static literals allocate nothing.
	idx_u64 = salt % 5
	expected_u64 = 10 + idx_u64
	r_u64 = Star.start_measure!("rodata read u64")
	got_u64 = (rodata_u64.get(idx_u64), rodata_u64.first(), rodata_u64.last(), rodata_u64.get_wrap(7 + idx_u64))
	r_u64_stats = r_u64.finish!()
	if got_u64 != (Ok(expected_u64), Ok(10), Ok(14), Ok(10 + (7 + idx_u64) % 5)) or OraclePolicy.lss_violated(r_u64_stats.allocs + r_u64_stats.reallocs != 0) {
		crash "rodata read u64 failed: ${Str.inspect(r_u64_stats)}"
	}

	# Mutating .rodata copies once and hands back a result_unique list whose
	# chained write runs in place with 0 allocations.
	w1 = Star.start_measure!("rodata set u64")
	copied_u64 = rodata_u64.set(1, v) ?? crash "rodata u64 set"
	w1_stats = w1.finish!()
	w2 = Star.start_measure!("rodata chained set u64")
	chained_u64 = copied_u64.set(3, v + 1) ?? crash "rodata u64 chained set"
	w2_stats = w2.finish!()
	if OraclePolicy.lss_violated(w1_stats.allocs + w1_stats.reallocs != 1 or w2_stats.allocs + w2_stats.reallocs != 0) {
		crash "rodata u64 set/chain allocs wrong: ${Str.inspect(w1_stats)} / ${Str.inspect(w2_stats)}"
	}
	if chained_u64 != [10, v, 12, v + 1, 14] or rodata_u64.get(1) != Ok(11) or rodata_u64.get(idx_u64) != Ok(expected_u64) {
		crash "rodata u64 mutation corrupted static literal"
	}

	# Static .rodata Str & List(List(Str)) & ZST plus no-op result_unique chains.
	str_swapped = (rodata_str.swap(1, 1) ?? crash "rodata str swap").set(0, s1) ?? crash "rodata str swap->set"
	if str_swapped != [s1, "static-rodata-beta-longer-than-24", "static-rodata-gamma-longer-than-24"] {
		crash "rodata str swap(1,1)->set wrong"
	}
	str_reserved = rodata_str.reserve(0).set(2, s2) ?? crash "rodata str reserve(0)->set"
	if str_reserved != ["static-rodata-alpha-longer-than-24", "static-rodata-beta-longer-than-24", s2] {
		crash "rodata str reserve(0)->set wrong"
	}
	single_rev = rodata_single_str.rev().set(0, s1) ?? crash "rodata single rev->set"
	if single_rev != [s1] or rodata_single_str.get(salt % 1) != Ok("static-single-str-longer-than-24-bytes") {
		crash "rodata single rev->set corrupted literal"
	}
	nested_upd = rodata_nested.update(0, |inner| inner.append(s1)) ?? crash "rodata nested update"
	if nested_upd != [["static-nested-alpha-longer-than-24", s1], [], ["static-nested-beta-longer-than-24", "static-nested-gamma-longer-than-24"]] {
		crash "rodata nested update wrong"
	}
	zst_w = Star.start_measure!("rodata zst set")
	zst_set = rodata_zst.set(1, {}) ?? crash "rodata zst set"
	zst_stats = zst_w.finish!()
	if zst_set != [{}, {}, {}] or OraclePolicy.lss_violated(zst_stats.allocs + zst_stats.reallocs != 0) {
		crash "rodata zst set wrong or allocated"
	}
	if rodata_str.get(salt % 3).is_err() or rodata_nested.get(salt % 3).is_err() or rodata_zst.get(salt % 3).is_err() {
		crash "rodata static constants altered"
	}
	Star.mark!("static rodata")
}

static_capacity_cow! : U64 => {}
static_capacity_cow! = |salt| {
	keep_static = |xs| if (salt == 999999999) [] else xs
	r = Star.start_measure!("static cap read")
	caps = (
		keep_static(static_cap_empty).capacity(),
		keep_static(static_cap_seeded).capacity(),
		keep_static(static_cap_str).capacity(),
	)
	r_stats = r.finish!()
	if caps != (12, 12, 10) or OraclePolicy.lss_violated(r_stats.allocs + r_stats.reallocs != 0) {
		crash "static capacity read failed: ${Str.inspect(caps)} ${Str.inspect(r_stats)}"
	}

	w1 = Star.start_measure!("static cap cow empty")
	cow_empty = static_cap_empty.append(salt + 1)
	w1_stats = w1.finish!()
	if cow_empty.capacity() != 12 or OraclePolicy.lss_violated(w1_stats.allocs + w1_stats.reallocs != 1) {
		crash "static_cap_empty CoW failed: cap=${cow_empty.capacity().to_str()} ${Str.inspect(w1_stats)}"
	}
	fill_w = Star.start_measure!("static cap fill empty")
	var $filled = cow_empty
	var $i = 1
	while $i < 12 {
		$filled = $filled.append(salt + $i + 1)
		$i = $i + 1
	}
	fill_stats = fill_w.finish!()
	if $filled.len() != 12 or $filled.capacity() != 12 or OraclePolicy.lss_violated(fill_stats.allocs + fill_stats.reallocs != 0) {
		crash "filling CoW static_cap_empty allocated: ${Str.inspect(fill_stats)}"
	}

	cow_seeded = static_cap_seeded.set(0, salt + 99) ?? crash "static_cap_seeded set"
	if cow_seeded.capacity() != 12 or cow_seeded != [salt + 99, 11] {
		crash "static_cap_seeded CoW failed"
	}
	cleared = keep_static(static_cap_seeded).clear()
	if cleared.capacity() != 12 or !cleared.is_empty() {
		crash "static_cap_seeded clear capacity failed: ${cleared.capacity().to_str()}"
	}

	runtime_s = "runtime-cap-str-longer-than-24-${salt.to_str()}"
	cow_str = static_cap_str.append(runtime_s)
	if cow_str.capacity() != 10 or cow_str != ["static-cap-elem-longer-than-24", runtime_s] {
		crash "static_cap_str CoW failed"
	}
	if !keep_static(static_cap_empty).is_empty() or keep_static(static_cap_empty).capacity() != 12 or keep_static(static_cap_seeded) != [10, 11] or keep_static(static_cap_str).len() != 1 {
		crash "static capacity constants were mutated"
	}
	Star.mark!("static capacity preserved")
}

update_nested_move! : U64 => {}
update_nested_move! = |salt| {
	s0 = "nested-move-0-longer-than-24-${salt.to_str()}"
	s1 = "nested-move-1-longer-than-24-${salt.to_str()}"
	s2 = "nested-move-2-longer-than-24-${salt.to_str()}"
	new_s = "nested-move-new-longer-than-24-${salt.to_str()}"
	outer = [
		List.with_capacity(4).append(s0),
		List.with_capacity(4).append(s1),
		List.with_capacity(4).append(s2),
	]
	w = Star.start_measure!("update nested unique")
	updated = outer.update(1, |inner| inner.append(new_s)) ?? crash "update nested unique failed"
	stats = w.finish!()
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs != 0) {
		crash "unique List.update copied outer or inner nested List(Str): ${Str.inspect(stats)}"
	}
	if updated != [[s0], [s1, new_s], [s2]] {
		crash "unique List.update nested wrong result"
	}
	if ListMut.footprint(
		{ storage: Whole, spare: 0, had_block: True, unit: False },
		{ calls: 0, released: 0, discarded: 0, out_block: True, lingering: 0 },
		ListMut.extra_copy(stats),
	) != ExtraCalls {
		crash "a copy inside unique nested update went undetected"
	}
	Star.mark!("mutant:update copied nested")

	# Shared outer list must copy both outer and inner, leaving alias intact.
	shared_outer = [
		List.with_capacity(4).append(s0),
		List.with_capacity(4).append(s1),
	]
	keep_outer = shared_outer
	shared_updated = shared_outer.update(1, |inner| inner.append(new_s)) ?? crash "update nested shared failed"
	if shared_updated != [[s0], [s1, new_s]] or keep_outer != [[s0], [s1]] {
		crash "shared List.update nested mutated alias"
	}
	Star.mark!("update nested unique move")
}

noop_result_unique_chains! : List(U64), U64 => {}
noop_result_unique_chains! = |values, salt| {
	fresh_s = "noop-chain-fresh-longer-than-24-${salt.to_str()}"
	src_vals = if (values.is_empty()) [1, 2, 3] else values
	str_list = ListMut.build(src_vals, ListMut.text_kind, 2)
	snap_vals = src_vals
	keep_str = str_list

	# swap(0, 0) -> set(0, fresh_s)
	swapped_noop = str_list.swap(0, 0) ?? crash "noop swap"
	w_swap = Star.start_measure!("noop swap->set")
	after_swap = swapped_noop.set(0, fresh_s) ?? crash "noop swap set"
	s_swap = w_swap.finish!()
	if OraclePolicy.lss_violated(s_swap.allocs + s_swap.reallocs != 0) {
		crash "noop swap did not produce a unique copy for chained set: ${Str.inspect(s_swap)}"
	}

	# reserve(0) -> set(0, fresh_s)
	res0 = str_list.reserve(0)
	w_res = Star.start_measure!("noop reserve(0)->set")
	after_res = res0.set(0, fresh_s) ?? crash "noop reserve(0) set"
	s_res = w_res.finish!()
	if OraclePolicy.lss_violated(s_res.allocs + s_res.reallocs != 0) {
		crash "noop reserve(0) did not produce a unique copy: ${Str.inspect(s_res)}"
	}

	# release_excess_capacity() on tight shared -> set(0, fresh_s)
	tight_shared = ListMut.build(src_vals, ListMut.text_kind, 0)
	keep_tight = tight_shared
	rel = tight_shared.release_excess_capacity()
	w_rel = Star.start_measure!("noop release->set")
	after_rel = rel.set(0, fresh_s) ?? crash "noop release set"
	s_rel = w_rel.finish!()
	if OraclePolicy.lss_violated(s_rel.allocs + s_rel.reallocs != 0) {
		crash "noop release_excess_capacity did not produce a unique copy: ${Str.inspect(s_rel)}"
	}

	# clear() on shared & empty shared spare -> append(fresh_s)
	empty_shared_spare = List.with_capacity(4)
	keep_empty = empty_shared_spare
	cleared_empty = empty_shared_spare.clear().append(fresh_s)
	cleared_nonempty = str_list.clear().append(fresh_s)
	if cleared_empty != [fresh_s] or cleared_nonempty != [fresh_s] or !keep_empty.is_empty() or keep_empty.capacity() != 4 {
		crash "noop clear->append corrupted alias or capacity"
	}

	# rev() on 0-item and 1-item shared lists -> append/set
	zero_shared = List.with_capacity(3)
	keep_zero = zero_shared
	one_shared = [ListMut.text(salt + 7)]
	keep_one = one_shared
	rev_zero = zero_shared.rev().append(fresh_s)
	rev_one = one_shared.rev().set(0, fresh_s) ?? crash "rev one set"
	if rev_zero != [fresh_s] or rev_one != [fresh_s] or !keep_zero.is_empty() or keep_one != [ListMut.text(salt + 7)] {
		crash "noop rev->mutate corrupted 0/1-item alias"
	}

	expected_mut = ListMut.take(snap_vals, 0).concat([9999]).concat(ListMut.skip(snap_vals, 1))
	_ = expected_mut
	ListMut.check_keep(keep_str, snap_vals, ListMut.text_kind, "noop chain keep_str")
	ListMut.check_keep(keep_tight, snap_vals, ListMut.text_kind, "noop chain keep_tight")
	if after_swap.len() != snap_vals.len() or after_res.len() != snap_vals.len() or after_rel.len() != snap_vals.len() {
		crash "noop chain wrong length"
	}
	Star.mark!("noop result_unique chain")
}

oob_set_append_chain! : U64 => {}
oob_set_append_chain! = |salt| {
	put = |state, item| {
		items = List.set(state.items, 1000, item) ?? List.append(state.items, item)
		{ items, last_size: Str.count_utf8_bytes(item) }
	}
	count = 3 + salt % 4
	var $state = { items: [], last_size: 0 }
	var $i = 0
	while $i < count {
		$state = put($state, "oob-set-append-item-${salt.to_str()}-${$i.to_str()}-longer-than-24")
		$i = $i + 1
	}
	if $state.items.len() != count or $state.last_size < 24 {
		crash "oob set->append chain wrong result"
	}
	Star.mark!("oob set then append")
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.values.len() > 24 or case.steps.len() > 24 or case.steps.any(|s| !ListMut.valid_shape(s.shape)) {
		return Fuzz.reject
	}
	salt = case.values.len()
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.plain_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.text_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.nested_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.unit_kind))
	Star.expect_no_leaks!(|| static_rodata_checks!(salt))
	Star.expect_no_leaks!(|| static_capacity_cow!(salt))
	Star.expect_no_leaks!(|| update_nested_move!(salt))
	Star.expect_no_leaks!(|| noop_result_unique_chains!(case.values, salt))
	Star.expect_no_leaks!(|| oob_set_append_chain!(salt))
	Fuzz.keep
}

## The same operation on every storage shape, in order.
across : Op -> List(Step)
across = |op| ListMut.every_shape.map(|shape| { shape, op })

cases : List({ name : Str, case : Case })
cases = [
	{ name: "empty", case: { values: [], steps: [Set(Front(0), 100), Replace(Front(0), 101), Update(Front(0), 102), Swap(Front(0), Front(0)), Get(Front(0)), GetWrap(Huge(0)), First, Last].map(|op| { shape: Exact, op }) } },
	{ name: "empty shapes", case: { values: [], steps: across(GetWrap(Front(0))).concat(across(Set(Front(0), 7))) } },
	{ name: "single", case: { values: [5], steps: across(Set(Front(0), 150)).concat(across(Set(Past(0), 151))) } },
	{ name: "single reads", case: { values: [1], steps: [Get(Front(0)), Get(Past(0)), GetWrap(Huge(0)), First, Last, Subscript(Back(0))].map(|op| { shape: Slice(2), op }) } },
	{ name: "last index", case: { values: [1, 2, 3, 4, 5, 6, 7, 8], steps: across(Replace(Back(0), 160)) } },
	{ name: "past the end", case: { values: [1, 2, 3, 4, 5, 6, 7, 8], steps: across(Replace(Past(0), 161)).concat(across(Update(Huge(0), 162))) } },
	{ name: "swap ends", case: { values: [10, 11, 12, 13, 14], steps: across(Swap(Front(0), Back(0))).concat(across(Swap(Back(0), Past(1)))) } },
	{ name: "update every shape", case: { values: [3, 4, 5, 6, 7, 8], steps: across(Update(Front(2), 170)) } },
	{ name: "wrap", case: { values: [20, 21, 22], steps: [GetWrap(Huge(0)), GetWrap(Huge(1)), GetWrap(Huge(2)), GetWrap(Past(4)), GetWrap(Back(0))].map(|op| { shape: Shared, op }) } },
	{ name: "carried slice chain", case: { values: [30, 31, 32, 33, 34, 35], steps: [{ shape: Slice(4), op: Set(Front(1), 180) }, { shape: Carried, op: Swap(Front(0), Back(0)) }, { shape: Carried, op: Update(Back(1), 181) }, { shape: Carried, op: Replace(Front(0), 182) }, { shape: Carried, op: Last }, { shape: Carried, op: Set(Front(2), 183) }] } },
	{ name: "swap same index", case: { values: [40, 41, 42, 43], steps: across(Swap(Front(1), Front(1))) } },
	{ name: "swap then set", case: { values: [40, 41, 42, 43], steps: across(SwapThenSet(Front(0), Back(0), Front(1), 186)) } },
	{ name: "swap same index then set", case: { values: [40, 41, 42, 43], steps: across(SwapThenSet(Front(1), Front(1), Front(0), 185)) } },
	{ name: "reads", case: { values: [50, 51, 52, 53], steps: across(First).concat(across(Subscript(Past(0)))).concat(across(Subscript(Front(2)))) } },
	{ name: "nested heavy", case: { values: [2, 5, 8, 11, 14, 17, 20, 23], steps: across(Set(Front(3), 190)).concat(across(Update(Back(2), 191))) } },
]

property = Fuzz.target_with!({
	name: "listMutPoint",
	generator: case_gen,
	test!,
	show: Str.inspect,
	examples: cases.map(|{ name, case }| Fuzz.example({ name, revision: "1", make: || case })),
}).with_goals(
	ListMut.shape_goals.concat(ListMut.footprint_goals).concat([
		"set",
		"replace",
		"update",
		"swap",
		"get",
		"subscript",
		"get_wrap",
		"first",
		"last",
		"set ok",
		"set out of bounds",
		"replace ok",
		"replace out of bounds",
		"update ok",
		"update out of bounds",
		"swap ok",
		"swap same index",
		"swap out of bounds",
		"swap then set",
		"swap same index then set",
		"get ok",
		"get out of bounds",
		"get_wrap wrapped",
		"get_wrap direct",
		"get_wrap empty",
		"first empty",
		"last empty",
		"nested release",
		"static rodata",
		"static capacity preserved",
		"update nested unique move",
		"noop result_unique chain",
		"oob set then append",
		"mutant:neighbour write",
		"mutant:new as prev",
		"mutant:one-sided swap",
		"mutant:clamped index",
		"mutant:update copied nested",
	]),
)

sizes : List(U64)
sizes = [1024, 2048, 4096, 8192, 16384, 32768]

sample : U64 -> List(U64)
sample = |n| List.repeat(0.U64, n).map_with_index(|_, index| index)

## n writes to a unique list: linear in place, quadratic if each copies.
set_all : List(U64) -> List(U64)
set_all = |list| {
	var $out = list
	for i in (0.U64).until(list.len()) {
		$out = $out.set(i, i * 3) ?? crash "in bounds"
	}
	$out
}

## Reverse by swapping ends.
swap_all : List(U64) -> List(U64)
swap_all = |list| {
	var $out = list
	n = list.len()
	for i in (0.U64).until(n // 2) {
		$out = $out.swap(i, n - 1 - i) ?? crash "in bounds"
	}
	$out
}

update_all : List(U64) -> List(U64)
update_all = |list| {
	var $out = list
	for i in (0.U64).until(list.len()) {
		$out = $out.update(i, |x| x + 1) ?? crash "in bounds"
	}
	$out
}

target = Star.suite([
	property,
	Bench.in_place({ name: "set every index", cases: sizes, setup: sample, update: set_all, max_growth: Linear }),
	Bench.in_place({ name: "swap ends inward", cases: sizes, setup: sample, update: swap_all, max_growth: Linear }),
	Bench.in_place({ name: "update every index", cases: sizes, setup: sample, update: update_all, max_growth: Linear }),
])
