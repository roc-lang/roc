app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListMut

## Copies within one list: `List.append_range_within`, which appends `count`
## elements read one at a time from `start` onward (so a range that runs past
## the original end repeats the freshly appended elements),
## `append_nonempty_range_within`, which does the same but rejects a zero
## count, so every result it returns is longer than its input, and
## `copy_range_within`, which overwrites a range with another range of the
## same list as if every source were read before any destination were
## written. Both write in place when the list is unique; append_range_within
## needs room for the range plus a word-copy scratch of at most 40 bytes.
## Copies make several positions refer to one element, so the model tracks
## element identities and releases only elements no position holds any more.
Count : [Small(U8), Huge(U8)]

Op : [AppendRange(ListMut.Pos, U8), AppendNonempty(ListMut.Pos, U8), CopyRange(ListMut.Pos, ListMut.Pos, Count), CopyThenSet(ListMut.Pos, ListMut.Pos, Count, ListMut.Pos, U64)]

Step : { shape : ListMut.Shape, op : Op }

Case : { values : List(U64), steps : List(Step) }

op_gen : Fuzz.Generator(Op)
op_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 3)
	{ value: p, state: state2 } = ListMut.pos_gen(state1)
	{ value: q, state: state3 } = ListMut.pos_gen(state2)
	{ value: size, state: state4 } = state3.u64_in_inclusive_range(0, 12)
	{ value: huge, state: state5 } = state4.u64_in_inclusive_range(0, 15)
	small = size.to_u8_wrap()
	count = if (huge == 0) Huge(small) else Small(small)
	{ value: r, state: state6 } = ListMut.pos_gen(state5)
	{ value: v, state: state7 } = state6.u64_in_inclusive_range(100, 199)
	op = match kind {
		0 => AppendRange(p, small)
		1 => CopyRange(p, q, count)
		2 => AppendNonempty(p, small)
		_ => CopyThenSet(p, q, count, r, v)
	}
	{ value: op, state: state7 }
}

case_gen : Fuzz.Generator(Case)
case_gen = {
	values: ListMut.values_gen,
	steps: Fuzz.list(Fuzz.map2(ListMut.shape_gen, op_gen, |shape, op| { shape, op }), 8),
}.Fuzz

count_of : Count -> U64
count_of = |count| match count {
	Small(k) => k.to_u64()
	Huge(k) => U64.highest - k.to_u64()
}

cell_at : List(ListMut.Cell), U64 -> ListMut.Cell
cell_at = |cells, index| {
	var $i = 0
	for c in cells {
		if $i == index {
			return c
		}
		$i = $i + 1
	}
	crash "reference read past the end of the cells"
}

## Append one element at a time, each read from the growing list.
appended_range : List(ListMut.Cell), U64, U64 -> List(ListMut.Cell)
appended_range = |cells, start, count| {
	var $out = cells
	var $j = 0
	while $j < count {
		$out = $out.concat([cell_at($out, start + $j)])
		$j = $j + 1
	}
	$out
}

## Read the whole source range, then write it over the destination.
copied_range : List(ListMut.Cell), U64, U64, U64 -> List(ListMut.Cell)
copied_range = |cells, dest, src, count|
	cells.sublist({ start: 0, len: dest }).concat(cells.sublist({ start: src, len: count })).concat(cells.sublist({ start: dest + count, len: cells.len() }))

## A naive forward element-by-element copy, wrong when the destination
## starts inside the source.
forward_copy : List(ListMut.Cell), U64, U64, U64 -> List(ListMut.Cell)
forward_copy = |cells, dest, src, count| {
	var $out = cells
	var $j = 0
	while $j < count {
		$out = copied_range($out, dest + $j, src + $j, 1)
		$j = $j + 1
	}
	$out
}

## Room for the range plus the scratch: 40 bytes is at most five 8-byte
## elements.
range_room : ListMut.Info, U64 -> Bool
range_room = |info, count| match info.storage {
	Whole | Unknown => info.spare >= count + 5
	_ => False
}

step! : Step, List(ListMut.Cell), List(a), ListMut.Kind(a) => ListMut.CellNext(a) where [a.is_eq : a, a -> Bool]
step! = |{ shape, op }, carried_cells, carried, kind| {
	values = ListMut.cell_values(carried_cells)
	cells = if (shape == Carried) carried_cells else ListMut.fresh_cells(values)
	{ list, keep, keep_values, info } = ListMut.prepare(shape, values, carried, kind)
	Star.mark!(ListMut.shape_goal(shape))
	n = values.len()
	rejected = { calls: 0, released: ListMut.weigh_cells(cells, kind.weight), discarded: 0, out_block: False, lingering: 0 }
	next = match op {
		AppendRange(p, size) => {
			start = ListMut.resolve(p, n)
			count = size.to_u64()
			{ value, stats } = Star.measure!("append_range_within", || list.append_range_within(start, count))
			if count == 0 {
				result = value ?? crash "append_range_within rejected a zero count"
				contract = { calls: 0, released: 0, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "append_range_within zero", stats)
				ListMut.check_content(result, values, kind, "append_range_within zero")
				Star.mark!(if (start >= n) "append_range_within zero past the end" else "append_range_within zero")
				{ cells, list: result }
			} else if start < n {
				result = value ?? crash "append_range_within rejected a start inside the list"
				expected = appended_range(cells, start, count)
				room = range_room(info, count)
				contract = { calls: if (room) 0 else 1, released: 0, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "append_range_within", stats)
				ListMut.check_content(result, ListMut.cell_values(expected), kind, "append_range_within")
				if result.capacity() < n + count {
					crash "append_range_within left less capacity than the length"
				}
				ListMut.footprint_mutants!(info, contract, stats)
				Star.mark!(if (room) "append_range_within in place" else "append_range_within grew")
				if start + count > n {
					Star.mark!("append_range_within repeats")
					# Reading only the original elements, clamped at its end.
					short = values.concat(values.sublist({ start, len: count }))
					if ListMut.content(result, short, kind) != WrongLength {
						crash "a clamped self-append went undetected"
					}
					Star.mark!("mutant:original only")
				}
				{ cells: expected, list: result }
			} else {
				if value.is_ok() {
					crash "append_range_within accepted a start past the end"
				}
				ListMut.require(ListMut.footprint_for_policy(info, rejected, stats), "append_range_within out of bounds", stats)
				Star.mark!("append_range_within out of bounds")
				{ cells, list: ListMut.build(values, kind, 0) }
			}
		}
		AppendNonempty(p, size) => {
			start = ListMut.resolve(p, n)
			count = size.to_u64()
			{ value, stats } = Star.measure!("append_nonempty_range_within", || list.append_nonempty_range_within(start, count))
			if count == 0 {
				match value {
					Err(EmptyRange) => {}
					_ => crash "append_nonempty_range_within did not reject a zero count as an empty range"
				}
				ListMut.require(ListMut.footprint_for_policy(info, rejected, stats), "append_nonempty_range_within empty range", stats)
				Star.mark!("append_nonempty_range_within empty range")
				{ cells, list: ListMut.build(values, kind, 0) }
			} else if start < n {
				result = match value {
					Ok(grown) => grown
					Err(_) => crash "append_nonempty_range_within rejected a start inside the list"
				}
				expected = appended_range(cells, start, count)
				room = range_room(info, count)
				contract = { calls: if (room) 0 else 1, released: 0, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "append_nonempty_range_within", stats)
				ListMut.check_content(result, ListMut.cell_values(expected), kind, "append_nonempty_range_within")
				if result.len() <= n {
					crash "append_nonempty_range_within returned a list that is no longer than its input"
				}
				Star.mark!(if (room) "append_nonempty_range_within in place" else "append_nonempty_range_within grew")
				if start + count > n {
					Star.mark!("append_nonempty_range_within repeats")
				}
				{ cells: expected, list: result }
			} else {
				match value {
					Err(OutOfBounds) => {}
					_ => crash "append_nonempty_range_within did not reject a start past the end as out of bounds"
				}
				ListMut.require(ListMut.footprint_for_policy(info, rejected, stats), "append_nonempty_range_within out of bounds", stats)
				Star.mark!("append_nonempty_range_within out of bounds")
				{ cells, list: ListMut.build(values, kind, 0) }
			}
		}
		CopyRange(p, q, c) => {
			dest = ListMut.resolve(p, n)
			src = ListMut.resolve(q, n)
			count = count_of(c)
			{ value, stats } = Star.measure!("copy_range_within", || list.copy_range_within(dest, src, count))
			if count == 0 {
				result = value ?? crash "copy_range_within rejected a zero count"
				contract = { calls: 0, released: 0, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "copy_range_within zero", stats)
				ListMut.check_content(result, values, kind, "copy_range_within zero")
				Star.mark!("copy_range_within zero")
				{ cells, list: result }
			} else if count <= n and dest <= n - count and src <= n - count {
				result = value ?? crash "copy_range_within rejected ranges inside the list"
				expected = copied_range(cells, dest, src, count)
				released = ListMut.released_cells(cells, expected, kind.weight)
				contract = { calls: if (info.storage == Aliased) 1 else 0, released, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "copy_range_within", stats)
				ListMut.check_content(result, ListMut.cell_values(expected), kind, "copy_range_within")
				ListMut.footprint_mutants!(info, contract, stats)
				Star.mark!(
					if dest == src {
						"copy_range_within onto itself"
					} else if dest + count <= src or src + count <= dest {
						"copy_range_within disjoint"
					} else if dest > src {
						"copy_range_within overlap forward"
					} else {
						"copy_range_within overlap backward"
					},
				)
				if released > 1 and info.storage == Whole {
					Star.mark!("nested release")
				}
				naive = forward_copy(cells, dest, src, count)
				if ListMut.distinguishable(kind, ListMut.cell_values(naive), ListMut.cell_values(expected)) {
					if ListMut.content(result, ListMut.cell_values(naive), kind) != WrongItem {
						crash "a forward copy over an overlapping range went undetected"
					}
					Star.mark!("mutant:forward copy")
				}
				reversed = copied_range(cells, src, dest, count)
				if ListMut.distinguishable(kind, ListMut.cell_values(reversed), ListMut.cell_values(expected)) {
					if ListMut.content(result, ListMut.cell_values(reversed), kind) != WrongItem {
						crash "swapped source and destination went undetected"
					}
					Star.mark!("mutant:swapped ranges")
				}
				{ cells: expected, list: result }
			} else {
				if value.is_ok() {
					crash "copy_range_within accepted a range outside the list"
				}
				ListMut.require(ListMut.footprint_for_policy(info, rejected, stats), "copy_range_within out of bounds", stats)
				Star.mark!(if (count > n) "copy_range_within count too large" else "copy_range_within out of bounds")
				{ cells, list: ListMut.build(values, kind, 0) }
			}
		}
		CopyThenSet(p, q, c, r, v) => {
			# The result of a copy within the list is unique, so the write that
			# follows may happen in place: neither may reach a retained
			# reference, even when the copy had nothing to move.
			dest = ListMut.resolve(p, n)
			src = ListMut.resolve(q, n)
			count = count_of(c)
			k = ListMut.resolve(r, n)
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!(
				"copy then set",
				|| (list.copy_range_within(dest, src, count) ?? []).set(k, fresh),
			)
			in_range = count == 0 or (count <= n and dest <= n - count and src <= n - count)
			if in_range and k < n {
				result = value ?? crash "copy then set rejected arguments inside the list"
				between = if (count == 0) cells else copied_range(cells, dest, src, count)
				expected = between.sublist({ start: 0, len: k }).concat([{ value: v, id: ListMut.next_id(cells) }]).concat(between.sublist({ start: k + 1, len: n }))
				released = ListMut.released_cells(cells, expected, kind.weight)
				contract = { calls: if (info.storage == Aliased) 1 else 0, released, discarded: 0, out_block: result.capacity() > 0, lingering: 0 }
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "copy then set", stats)
				ListMut.check_content(result, ListMut.cell_values(expected), kind, "copy then set")
				Star.mark!(if (dest == src and count > 0) "copy onto itself then set" else "copy then set")
				{ cells: expected, list: result }
			} else {
				if value.is_ok() {
					crash "copy then set accepted arguments outside the list"
				}
				copy_calls = if (in_range and count > 0 and info.storage == Aliased) 1 else 0
				temp_freed = if (info.storage == Aliased) stats.allocs else 0
				ListMut.require(ListMut.footprint_for_policy(info, { ..rejected, calls: copy_calls, discarded: (kind.weight)(v) + temp_freed }, stats), "copy then set out of bounds", stats)
				{ cells, list: ListMut.build(values, kind, 0) }
			}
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
	Star.expect_no_leaks!(|| ListMut.run_cells!(case.values, case.steps, step!, ListMut.plain_kind))
	Star.expect_no_leaks!(|| ListMut.run_cells!(case.values, case.steps, step!, ListMut.text_kind))
	Star.expect_no_leaks!(|| ListMut.run_cells!(case.values, case.steps, step!, ListMut.nested_kind))
	Star.expect_no_leaks!(|| ListMut.run_cells!(case.values, case.steps, step!, ListMut.unit_kind))
	Fuzz.keep
}

across : Op -> List(Step)
across = |op| ListMut.every_shape.map(|shape| { shape, op })

eight : List(U64)
eight = [10, 11, 12, 13, 14, 15, 16, 17]

chained : List(Op) -> List(Step)
chained = |ops| ops.map(|op| { shape: Carried, op })

cases : List({ name : Str, case : Case })
cases = [
	{ name: "empty appends", case: { values: [], steps: across(AppendRange(Front(0), 0)).concat(across(AppendRange(Front(0), 1))) } },
	{ name: "empty copies", case: { values: [], steps: across(CopyRange(Front(0), Front(0), Small(0))).concat(across(CopyRange(Front(0), Front(0), Small(1)))) } },
	{ name: "single", case: { values: [3], steps: across(AppendRange(Front(0), 4)).concat(across(CopyRange(Front(0), Front(0), Small(1)))) } },
	{ name: "doc examples", case: { values: [1, 2], steps: [{ shape: Exact, op: AppendRange(Back(0), 4) }, { shape: Exact, op: AppendRange(Front(0), 3) }, { shape: Exact, op: AppendRange(Past(3), 1) }] } },
	{ name: "repeat past the end", case: { values: eight, steps: across(AppendRange(Back(1), 12)) } },
	{ name: "nonempty appends", case: { values: eight, steps: across(AppendNonempty(Front(2), 3)).concat(across(AppendNonempty(Back(1), 12))) } },
	{ name: "nonempty rejections", case: { values: eight, steps: across(AppendNonempty(Front(3), 0)).concat(across(AppendNonempty(Past(0), 1))).concat([{ shape: Exact, op: AppendNonempty(Past(0), 0) }]) } },
	{ name: "nonempty spare room", case: { values: eight, steps: [{ shape: Spare(20), op: AppendNonempty(Front(2), 12) }, { shape: Spare(16), op: AppendNonempty(Front(0), 12) }] } },
	{ name: "empty nonempty appends", case: { values: [], steps: across(AppendNonempty(Front(0), 0)).concat(across(AppendNonempty(Front(0), 1))) } },
	{ name: "zero count", case: { values: eight, steps: across(AppendRange(Front(3), 0)) } },
	{ name: "copy then set", case: { values: eight, steps: across(CopyThenSet(Front(0), Front(4), Small(4), Back(0), 191)).concat(across(CopyThenSet(Front(0), Front(4), Small(0), Back(0), 192))) } },
	{ name: "copy onto itself then set", case: { values: eight, steps: across(CopyThenSet(Front(2), Front(2), Small(3), Front(0), 190)) } },
	{ name: "spare room", case: { values: eight, steps: [{ shape: Spare(20), op: AppendRange(Front(2), 12) }, { shape: Spare(17), op: AppendRange(Front(0), 12) }, { shape: Spare(16), op: AppendRange(Front(0), 12) }] } },
	{ name: "overlap forward", case: { values: eight, steps: across(CopyRange(Front(2), Front(0), Small(5))) } },
	{ name: "overlap backward", case: { values: eight, steps: across(CopyRange(Front(0), Front(2), Small(5))) } },
	{ name: "whole list", case: { values: eight, steps: across(CopyRange(Front(0), Front(0), Small(8))) } },
	{ name: "bounds", case: { values: eight, steps: [CopyRange(Front(1), Front(0), Small(8)), CopyRange(Back(0), Front(0), Small(2)), CopyRange(Huge(0), Front(0), Small(1)), CopyRange(Front(0), Huge(3), Small(1)), CopyRange(Front(0), Front(0), Huge(0)), CopyRange(Front(0), Front(0), Small(9)), AppendRange(Huge(0), 3), AppendRange(Past(0), 0)].map(|op| { shape: Exact, op }) } },
	{ name: "shared copies", case: { values: [5, 6, 7], steps: [{ shape: Shared, op: AppendRange(Front(0), 6) }].concat(chained([CopyRange(Front(0), Back(0), Small(1)), CopyRange(Front(3), Front(0), Small(6)), AppendRange(Back(0), 2), CopyRange(Front(1), Front(0), Small(4))])) } },
	{ name: "slice chain", case: { values: eight, steps: [{ shape: Slice(5), op: CopyRange(Front(0), Front(4), Small(3)) }].concat(chained([AppendRange(Front(1), 3), CopyRange(Back(1), Front(0), Small(2))])) } },
]

property = Fuzz.target_with!({
	name: "listMutWithin",
	generator: case_gen,
	test!,
	show: Str.inspect,
	examples: cases.map(|{ name, case }| Fuzz.example({ name, revision: "1", make: || case })),
}).with_goals(
	ListMut.shape_goals.concat(ListMut.footprint_goals).concat([
		"append_range_within",
		"copy_range_within",
		"append_range_within zero",
		"append_range_within zero past the end",
		"append_range_within in place",
		"append_range_within grew",
		"append_range_within repeats",
		"append_range_within out of bounds",
		"append_nonempty_range_within",
		"append_nonempty_range_within empty range",
		"append_nonempty_range_within in place",
		"append_nonempty_range_within grew",
		"append_nonempty_range_within repeats",
		"append_nonempty_range_within out of bounds",
		"copy_range_within zero",
		"copy_range_within onto itself",
		"copy_range_within disjoint",
		"copy_range_within overlap forward",
		"copy_range_within overlap backward",
		"copy_range_within count too large",
		"copy_range_within out of bounds",
		"copy then set",
		"copy onto itself then set",
		"nested release",
		"mutant:original only",
		"mutant:forward copy",
		"mutant:swapped ranges",
	]),
)

sizes : List(U64)
sizes = [1024, 2048, 4096, 8192, 16384, 32768]

sample : U64 -> List(U64)
sample = |n| List.repeat(0.U64, n).map_with_index(|_, index| index)

## Double a list repeatedly by appending it to itself in chunks: linear
## overall when each append amortizes its growth.
self_append : U64 -> List(U64)
self_append = |n| {
	var $out = [1, 2, 3, 4]
	while $out.len() < n {
		$out = $out.append_range_within(0, 4) ?? crash "start in bounds"
	}
	$out
}

## Slide a window across a unique list in place, one copy per element.
slide : List(U64) -> List(U64)
slide = |list| {
	var $out = list
	n = list.len()
	for i in (0.U64).until(n - 8) {
		$out = $out.copy_range_within(i, i + 1, 8) ?? crash "in bounds"
	}
	$out
}

target = Star.suite([
	property,
	Bench.workload({ name: "self append", cases: sizes, setup: |n| n, run: self_append, max_growth: Linear }),
	Bench.in_place({ name: "slide window", cases: sizes, setup: sample, update: slide, max_growth: Linear }),
])
