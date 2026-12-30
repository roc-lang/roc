app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListMut
import OraclePolicy

## Point writes and reads: `List.set`, `replace`, `swap`, `update`, `update!`,
## `update_try` and `update_try!`, which write in place when the list is
## unique, and `get`, `subscript`, `get_wrap`, `first` and `last`, which never
## allocate. An updater that refuses leaves no list behind, so everything the
## input alone owned must be released exactly once. Each step
## materializes the model in one storage shape, measures only the operation,
## and checks the result against a reference built from `sublist` and
## `concat`, any retained reference against its snapshot, and the
## allocation balance against the ownership contract in `ListMut`.
Op : [
	Set(ListMut.Pos, U64),
	Replace(ListMut.Pos, U64),
	Update(ListMut.Pos, U64),
	UpdateEffect(ListMut.Pos, U64),
	UpdateTry(ListMut.Pos, U64, Fate),
	UpdateTryEffect(ListMut.Pos, U64, Fate),
	Swap(ListMut.Pos, ListMut.Pos),
	SwapThenSet(ListMut.Pos, ListMut.Pos, ListMut.Pos, U64),
	Get(ListMut.Pos),
	Subscript(ListMut.Pos),
	GetWrap(ListMut.Pos),
	First,
	Last,
]

## Whether a fallible updater returns the new element or an error.
Fate : [Accept, Refuse]

Step : { shape : ListMut.Shape, op : Op }

Case : { values : List(U64), steps : List(Step) }

op_gen : Fuzz.Generator(Op)
op_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 14)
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
		9 => UpdateEffect(pos, v)
		10 => UpdateTry(pos, v, Accept)
		11 => UpdateTry(pos, v, Refuse)
		12 => UpdateTryEffect(pos, v, Accept)
		13 => UpdateTryEffect(pos, v, Refuse)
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

## What one update of the element at `index` was given and returned.
Updated(a) : {
	label : Str,
	index : U64,
	v : U64,
	fate : Fate,
	value : Try(List(a), [OutOfBounds, Refused(U64)]),
	measured : Star.Stats,
}

## Judge an update against the reference. A refusal consumes the input and
## the new element and returns no list.
judge_update! : Updated(a), List(U64), ListMut.Info, ListMut.Kind(a) => ListMut.Next(a) where [a.is_eq : a, a -> Bool]
judge_update! = |{ label, index, v, fate, value, measured }, values, info, kind| {
	# Boxy creates and consumes the capturing updater inside the
	# measurement, in addition to the measurement closure.
	callback = OraclePolicy.when_boxy(1.U64, 0)
	stats = { ..measured, allocs: measured.allocs - callback, deallocs: measured.deallocs - callback }
	in_bounds = index < values.len()
	match value {
		Ok(result) => {
			if !in_bounds or fate == Refuse {
				crash "${label} returned a list instead of an error"
			}
			expected = written(values, index, v)
			released = (kind.weight)(ListMut.at_or_crash(values, index))
			contract = { calls: write_calls(info), released, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
			ListMut.require(ListMut.footprint_for_policy(info, contract, stats), label, stats)
			ListMut.check_content(result, expected, kind, label)
			ListMut.footprint_mutants!(info, contract, stats)
			Star.mark!("${label} ok")
			{ values: expected, list: result }
		}
		Err(error) => {
			expected = if !in_bounds {
				OutOfBounds
			} else if fate == Refuse {
				Refused(v)
			} else {
				crash "${label} failed inside the list"
			}
			if error != expected {
				crash "${label} returned the wrong error"
			}
			contract = ListMut.rejected(values, kind, (kind.weight)(v))
			ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "${label} error", stats)
			ListMut.footprint_mutants!(info, contract, stats)
			Star.mark!(if (in_bounds) "${label} refused" else "${label} out of bounds")
			{ values, list: ListMut.build(values, kind, 0) }
		}
	}
}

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
		UpdateEffect(pos, v) => {
			i = ListMut.resolve(pos, n)
			fresh = (kind.make)(v)
			witness = (kind.make)(if (i < n) ListMut.at_or_crash(values, i) else v)
			transform! = |item| {
				Star.mark!("update! ran")
				if (i < n and item == witness) fresh else crash "update! applied its function to the wrong element"
			}
			{ value, stats: measured } = Star.measure!("update!", || list.update!(i, transform!))
			ListMut.check_content([witness], [if (i < n) ListMut.at_or_crash(values, i) else v], kind, "update! witness")
			widened = match value {
				Ok(result) => Ok(result)
				Err(OutOfBounds) => Err(OutOfBounds)
			}
			judge_update!({ label: "update!", index: i, v, fate: Accept, value: widened, measured }, values, info, kind)
		}
		UpdateTry(pos, v, fate) => {
			i = ListMut.resolve(pos, n)
			fresh = (kind.make)(v)
			witness = (kind.make)(if (i < n) ListMut.at_or_crash(values, i) else v)
			refuse = fate == Refuse
			transform = |item| if i >= n or item != witness {
				crash "update_try applied its function to the wrong element"
			} else if refuse {
				Err(Refused(v))
			} else {
				Ok(fresh)
			}
			{ value, stats: measured } = Star.measure!("update_try", || list.update_try(i, transform))
			ListMut.check_content([witness], [if (i < n) ListMut.at_or_crash(values, i) else v], kind, "update_try witness")
			judge_update!({ label: "update_try", index: i, v, fate, value, measured }, values, info, kind)
		}
		UpdateTryEffect(pos, v, fate) => {
			i = ListMut.resolve(pos, n)
			fresh = (kind.make)(v)
			witness = (kind.make)(if (i < n) ListMut.at_or_crash(values, i) else v)
			refuse = fate == Refuse
			transform! = |item| {
				Star.mark!("update_try! ran")
				if i >= n or item != witness {
					crash "update_try! applied its function to the wrong element"
				} else if refuse {
					Err(Refused(v))
				} else {
					Ok(fresh)
				}
			}
			{ value, stats: measured } = Star.measure!("update_try!", || list.update_try!(i, transform!))
			ListMut.check_content([witness], [if (i < n) ListMut.at_or_crash(values, i) else v], kind, "update_try! witness")
			judge_update!({ label: "update_try!", index: i, v, fate, value, measured }, values, info, kind)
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

test! : Case => Fuzz.Outcome
test! = |case| {
	if case.values.len() > 24 or case.steps.len() > 24 or case.steps.any(|s| !ListMut.valid_shape(s.shape)) {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.plain_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.text_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.nested_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.unit_kind))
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
	{ name: "update! every shape", case: { values: [3, 4, 5, 6, 7, 8], steps: across(UpdateEffect(Front(2), 171)).concat(across(UpdateEffect(Past(0), 172))) } },
	{ name: "update_try every shape", case: { values: [3, 4, 5, 6, 7, 8], steps: across(UpdateTry(Front(2), 173, Accept)).concat(across(UpdateTry(Past(0), 174, Refuse))) } },
	{ name: "update_try! every shape", case: { values: [3, 4, 5, 6, 7, 8], steps: across(UpdateTryEffect(Front(2), 175, Accept)).concat(across(UpdateTryEffect(Past(0), 176, Refuse))) } },
	{ name: "refuse single", case: { values: [5], steps: across(UpdateTry(Front(0), 177, Refuse)).concat(across(UpdateTryEffect(Front(0), 178, Refuse))) } },
	{ name: "refuse first", case: { values: [2, 5, 8, 11], steps: across(UpdateTry(Front(0), 179, Refuse)).concat(across(UpdateTryEffect(Front(0), 180, Refuse))) } },
	{ name: "refuse middle", case: { values: [2, 5, 8, 11], steps: across(UpdateTry(Front(1), 181, Refuse)).concat(across(UpdateTryEffect(Back(1), 182, Refuse))) } },
	{ name: "refuse last", case: { values: [2, 5, 8, 11], steps: across(UpdateTry(Back(0), 183, Refuse)).concat(across(UpdateTryEffect(Back(0), 184, Refuse))) } },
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
		"update!",
		"update_try",
		"update_try!",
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
		"update! ok",
		"update! ran",
		"update! out of bounds",
		"update_try ok",
		"update_try refused",
		"update_try out of bounds",
		"update_try! ok",
		"update_try! ran",
		"update_try! refused",
		"update_try! out of bounds",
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
		"mutant:neighbour write",
		"mutant:new as prev",
		"mutant:one-sided swap",
		"mutant:clamped index",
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

update_try_all : List(U64) -> List(U64)
update_try_all = |list| {
	var $out = list
	for i in (0.U64).until(list.len()) {
		$out = $out.update_try(i, |x| if (x > 1000000) Err(TooBig) else Ok(x + 1)) ?? crash "in bounds"
	}
	$out
}

target = Star.suite([
	property,
	Bench.in_place({ name: "set every index", cases: sizes, setup: sample, update: set_all, max_growth: Linear }),
	Bench.in_place({ name: "swap ends inward", cases: sizes, setup: sample, update: swap_all, max_growth: Linear }),
	Bench.in_place({ name: "update every index", cases: sizes, setup: sample, update: update_all, max_growth: Linear }),
	Bench.in_place({ name: "update_try every index", cases: sizes, setup: sample, update: update_try_all, max_growth: Linear }),
])
