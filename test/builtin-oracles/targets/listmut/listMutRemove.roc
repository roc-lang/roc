app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListMut

## Removal: `List.drop_at`, `drop_swap` and `clear`. A unique list removes in
## place and releases the removed elements before the statement ends; an
## aliased one keeps them for the other reference and copies at most once.
## Dropping the first element, or shrinking a seamless slice, may instead
## produce a slice whose allocation keeps the dropped element until the list
## is freed (`lingering` in `ListMut`); every run ends with a leak check, so
## a lingering element must still be released with its list.
Op : [DropAt(ListMut.Pos), DropSwap(ListMut.Pos), Clear]

Step : { shape : ListMut.Shape, op : Op }

Case : { values : List(U64), steps : List(Step) }

op_gen : Fuzz.Generator(Op)
op_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 6)
	{ value: pos, state: state2 } = ListMut.pos_gen(state1)
	op = match kind {
		0 | 1 | 2 => DropAt(pos)
		3 | 4 | 5 => DropSwap(pos)
		_ => Clear
	}
	{ value: op, state: state2 }
}

case_gen : Fuzz.Generator(Case)
case_gen = {
	values: ListMut.values_gen,
	steps: Fuzz.list(Fuzz.map2(ListMut.shape_gen, op_gen, |shape, op| { shape, op }), 8),
}.Fuzz

removed : List(U64), U64 -> List(U64)
removed = |values, i| ListMut.take(values, i).concat(ListMut.skip(values, i + 1))

## The last element moves into the hole.
swap_removed : List(U64), U64 -> List(U64)
swap_removed = |values, i| {
	n = values.len()
	front = ListMut.take(values, n - 1)
	if i == n - 1 {
		front
	} else {
		ListMut.take(front, i).concat([ListMut.at_or_crash(values, n - 1)]).concat(ListMut.skip(front, i + 1))
	}
}

## Only a slice result may keep a dropped element: one dropped from the
## front of any list, or any element dropped from a seamless slice.
may_linger : ListMut.Info, Bool -> Bool
may_linger = |info, front| match info.storage {
	Window(_) | Unknown => True
	Whole => front
	Aliased => False
}

## A unique list that owns its whole allocation removes in place; anything
## else may copy once.
remove_calls : ListMut.Info -> U64
remove_calls = |info| if (info.storage == Whole) 0 else 1

step! : Step, List(U64), List(a), ListMut.Kind(a) => ListMut.Next(a) where [a.is_eq : a, a -> Bool]
step! = |{ shape, op }, values, carried, kind| {
	{ list, keep, keep_values, info } = ListMut.prepare(shape, values, carried, kind)
	Star.mark!(ListMut.shape_goal(shape))
	n = values.len()
	next = match op {
		DropAt(pos) => {
			i = ListMut.resolve(pos, n)
			# Measure the operation directly so a captured reference
			# cannot make the input shared during the drop.
			window = Star.start_measure!("drop_at")
			value = list.drop_at(i)
			stats = window.finish!()
			if i < n {
				expected = removed(values, i)
				gone = (kind.weight)(ListMut.at_or_crash(values, i))
				lingering = if (may_linger(info, i == 0)) gone else 0
				contract = { calls: remove_calls(info), released: gone, discarded: 0, out_block: value.capacity() > 0, lingering }
				ListMut.require(ListMut.direct_footprint(info, contract, stats), "drop_at", stats)
				ListMut.check_content(value, expected, kind, "drop_at")
				ListMut.direct_mutants!(info, contract, stats)
				Star.mark!(if (i == 0) "drop_at first" else if (i == n - 1) "drop_at last" else "drop_at middle")
				if gone > 1 and info.storage == Whole and lingering == 0 {
					Star.mark!("nested release")
				}
				if i + 1 < n and ListMut.differ(kind, ListMut.at_or_crash(values, i), ListMut.at_or_crash(values, i + 1)) {
					# The following element dropped instead.
					if ListMut.content(value, removed(values, i + 1), kind) != WrongItem {
						crash "dropping the neighbouring element went undetected"
					}
					Star.mark!("mutant:dropped neighbour")
				}
				{ values: expected, list: value }
			} else {
				# Out of bounds returns the list unchanged.
				contract = { calls: 0, released: 0, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.direct_footprint(info, contract, stats), "drop_at out of bounds", stats)
				ListMut.check_content(value, values, kind, "drop_at out of bounds")
				Star.mark!("drop_at out of bounds")
				if n > 0 {
					# Dropping the last element whatever the index.
					if ListMut.content(value, removed(values, n - 1), kind) != WrongLength {
						crash "an out-of-bounds drop that removed an element went undetected"
					}
					Star.mark!("mutant:clamped drop")
				}
				{ values, list: value }
			}
		}
		DropSwap(pos) => {
			i = ListMut.resolve(pos, n)
			window = Star.start_measure!("drop_swap")
			value = list.drop_swap(i)
			stats = window.finish!()
			if i < n {
				expected = swap_removed(values, i)
				gone = (kind.weight)(ListMut.at_or_crash(values, i))
				lingering = if (may_linger(info, False)) gone else 0
				contract = { calls: if (info.storage == Aliased) 1 else 0, released: gone, discarded: 0, out_block: value.capacity() > 0, lingering }
				ListMut.require(ListMut.direct_footprint(info, contract, stats), "drop_swap", stats)
				ListMut.check_content(value, expected, kind, "drop_swap")
				ListMut.direct_mutants!(info, contract, stats)
				Star.mark!(if (i == n - 1) "drop_swap last" else "drop_swap moved")
				if i + 2 < n and ListMut.differ(kind, ListMut.at_or_crash(values, i + 1), ListMut.at_or_crash(values, n - 1)) {
					# An order-preserving removal instead of the swap.
					if ListMut.content(value, removed(values, i), kind) != WrongItem {
						crash "an order-preserving drop_swap went undetected"
					}
					Star.mark!("mutant:kept order")
				}
				{ values: expected, list: value }
			} else {
				contract = { calls: 0, released: 0, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.direct_footprint(info, contract, stats), "drop_swap out of bounds", stats)
				ListMut.check_content(value, values, kind, "drop_swap out of bounds")
				Star.mark!("drop_swap out of bounds")
				{ values, list: value }
			}
		}
		Clear => {
			capacity_before = n + info.spare
			window = Star.start_measure!("clear")
			value = list.clear()
			stats = window.finish!()
			contract = { calls: 0, released: ListMut.weigh(values, kind.weight), discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
			ListMut.require(ListMut.direct_footprint(info, contract, stats), "clear", stats)
			ListMut.check_content(value, [], kind, "clear")
			if info.storage == Whole {
				# A unique list keeps its whole capacity for refilling.
				if value.capacity() != capacity_before {
					crash "clear changed the capacity of a unique list from ${capacity_before.to_str()} to ${value.capacity().to_str()}"
				}
				Star.mark!(if (capacity_before > 0) "clear kept capacity" else "clear empty")
				if capacity_before > 0 {
					# Clearing to a fresh empty list instead.
					if [].capacity() == capacity_before {
						crash "a clear that dropped the capacity went undetected"
					}
					Star.mark!("mutant:dropped capacity")
				}
				if ListMut.weigh(values, kind.weight) > 1 {
					Star.mark!("clear released elements")
				}
			}
			if n > 0 {
				# Keeping the length.
				if ListMut.content(ListMut.build(values, kind, 0), [], kind) != WrongLength {
					crash "a clear that kept the items went undetected"
				}
				Star.mark!("mutant:kept items")
			}
			ListMut.direct_mutants!(info, contract, stats)
			{ values: [], list: value }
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
	if case.steps.is_empty() {
		_ = Star.measure!("empty", || List.with_capacity(0))
		{}
	}
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.plain_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.text_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.nested_kind))
	Star.expect_no_leaks!(|| ListMut.run!(case.values, case.steps, step!, ListMut.unit_kind))
	Fuzz.keep
}

across : Op -> List(Step)
across = |op| ListMut.every_shape.map(|shape| { shape, op })

ten : List(U64)
ten = [10, 11, 12, 13, 14, 15, 16, 17, 18, 19]

cases : List({ name : Str, case : Case })
cases = [
	{ name: "empty", case: { values: [], steps: across(DropAt(Front(0))).concat(across(DropSwap(Front(0)))).concat(across(Clear)) } },
	{ name: "single", case: { values: [4], steps: across(DropAt(Past(0))).concat([{ shape: Spare(3), op: DropAt(Front(0)) }, { shape: Carried, op: Clear }]) } },
	{ name: "single swap", case: { values: [4], steps: [{ shape: Slice(2), op: DropSwap(Front(0)) }, { shape: Shared, op: DropSwap(Front(0)) }, { shape: Exact, op: DropSwap(Huge(0)) }] } },
	{ name: "first", case: { values: ten, steps: across(DropAt(Front(0))) } },
	{ name: "last", case: { values: ten, steps: across(DropAt(Back(0))) } },
	{ name: "middle", case: { values: ten, steps: across(DropAt(Front(3))) } },
	{ name: "past the end", case: { values: ten, steps: across(DropAt(Past(0))).concat(across(DropSwap(Huge(0)))) } },
	{ name: "swap first", case: { values: ten, steps: across(DropSwap(Front(0))) } },
	{ name: "swap last", case: { values: ten, steps: across(DropSwap(Back(0))) } },
	{ name: "clear", case: { values: ten, steps: across(Clear) } },
	{ name: "clear spare", case: { values: [2, 5, 8], steps: [{ shape: Spare(20), op: Clear }, { shape: Carried, op: DropAt(Front(0)) }, { shape: Carried, op: Clear }] } },
	{ name: "drain front", case: { values: [1, 2, 4, 5, 7], steps: [DropAt(Front(0)), DropAt(Front(0)), DropAt(Front(0)), DropAt(Front(0)), DropAt(Front(0)), DropAt(Front(0))].map(|op| { shape: Carried, op }) } },
	{ name: "drain swap", case: { values: [1, 2, 4, 5, 7], steps: [{ shape: Slice(4), op: DropSwap(Front(1)) }, { shape: Carried, op: DropSwap(Front(0)) }, { shape: Carried, op: DropAt(Back(0)) }, { shape: Carried, op: DropSwap(Back(0)) }, { shape: Carried, op: DropAt(Front(0)) }] } },
]

property = Fuzz.target_with!({
	name: "listMutRemove",
	generator: case_gen,
	test!,
	show: Str.inspect,
	examples: cases.map(|{ name, case }| Fuzz.example({ name, revision: "1", make: || case })),
}).with_goals(
	ListMut.shape_goals.concat(ListMut.footprint_goals).concat([
		"drop_at",
		"drop_swap",
		"clear",
		"drop_at first",
		"drop_at last",
		"drop_at middle",
		"drop_at out of bounds",
		"drop_swap last",
		"drop_swap moved",
		"drop_swap out of bounds",
		"clear kept capacity",
		"clear empty",
		"clear released elements",
		"nested release",
		"mutant:dropped neighbour",
		"mutant:clamped drop",
		"mutant:kept order",
		"mutant:dropped capacity",
		"mutant:kept items",
	]),
)

sizes : List(U64)
sizes = [1024, 2048, 4096, 8192, 16384, 32768]

sample : U64 -> List(U64)
sample = |n| List.repeat(0.U64, n).map_with_index(|_, index| index)

## Empty a unique list one element at a time from each end, and by moving
## the last element into the hole: linear when each removal is O(1).
drain : (List(U64) -> List(U64)) -> (List(U64) -> List(U64))
drain = |remove| |list| {
	var $out = list
	for _ in (0.U64).until(list.len()) {
		$out = remove($out)
	}
	$out
}

target = Star.suite([
	property,
	Bench.in_place({ name: "drop_at last", cases: sizes, setup: sample, update: drain(|l| l.drop_at(l.len() - 1)), max_growth: Linear }),
	Bench.in_place({ name: "drop_at first", cases: sizes, setup: sample, update: drain(|l| l.drop_at(0)), max_growth: Linear }),
	Bench.in_place({ name: "drop_swap first", cases: sizes, setup: sample, update: drain(|l| l.drop_swap(0)), max_growth: Linear }),
	Bench.in_place({ name: "clear", cases: sizes, setup: sample, update: |l| l.clear(), max_growth: Constant }),
])
