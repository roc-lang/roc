app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListMut
import OraclePolicy

## The List functions that build a fresh list with unchecked appends into an
## exactly sized allocation: `insert`, `rev`, `intersperse`, `chunks_of`,
## `repeat`, `join` and `from_iter`. Each allocates at most its one result
## buffer (`chunks_of` its outer list, whose chunks are slices of the input),
## consumes its input so a unique input's allocation is released before the
## statement ends while its elements move into the result, and leaves an
## aliased input intact. `intersperse` and `repeat` make several positions
## refer to one element, so the model tracks element identities.
IterKind : [Forward, Backward, Unsized]

Group : { size : U8, inner : [Own, Alias, Cut(U8)] }

Op : [
	Insert(ListMut.Pos, U64),
	Rev,
	Intersperse(U64),
	ChunksOf(U8),
	Repeat(U8, U64),
	FromIter(IterKind),
	Join(List(Group), Bool),
]

Step : { shape : ListMut.Shape, op : Op }

Case : { values : List(U64), steps : List(Step) }

group_gen : Fuzz.Generator(Group)
group_gen = |state0| {
	{ value: size, state: state1 } = state0.u64_in_inclusive_range(0, 6)
	{ value: kind, state: state2 } = state1.u64_in_inclusive_range(0, 2)
	{ value: cut, state: state3 } = state2.u64_in_inclusive_range(1, 4)
	inner = match kind {
		0 => Own
		1 => Alias
		_ => Cut(cut.to_u8_wrap())
	}
	{ value: { size: size.to_u8_wrap(), inner }, state: state3 }
}

op_gen : Fuzz.Generator(Op)
op_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 6)
	{ value: pos, state: state2 } = ListMut.pos_gen(state1)
	{ value: v, state: state3 } = state2.u64_in_inclusive_range(100, 199)
	{ value: small, state: state4 } = state3.u64_in_inclusive_range(0, 7)
	{ value: groups, state: state5 } = Fuzz.list(group_gen, 6)(state4)
	# Repetitions past one growth step, so building by appending would show.
	{ value: reps, state: state6 } = state5.u64_in_inclusive_range(0, 20)
	k = small.to_u8_wrap()
	op = match kind {
		0 => Insert(pos, v)
		1 => Rev
		2 => Intersperse(v)
		3 => ChunksOf(k)
		4 => Repeat(reps.to_u8_wrap(), v)
		5 => FromIter(if (small < 3) Forward else if (small < 6) Backward else Unsized)
		_ => Join(groups, small % 2 == 0)
	}
	{ value: op, state: state6 }
}

case_gen : Fuzz.Generator(Case)
case_gen = {
	values: ListMut.values_gen,
	steps: Fuzz.list(Fuzz.map2(ListMut.shape_gen, op_gen, |shape, op| { shape, op }), 6),
}.Fuzz

reversed : List(a) -> List(a)
reversed = |items| {
	var $out = []
	for item in items {
		$out = [item].concat($out)
	}
	$out
}

interspersed : List(ListMut.Cell), ListMut.Cell -> List(ListMut.Cell)
interspersed = |cells, sep| {
	var $out = []
	for c in cells {
		$out = if ($out.is_empty()) [c] else $out.concat([sep, c])
	}
	$out
}

## Consecutive pieces of at most `size` values.
pieces : List(U64), U64 -> List(List(U64))
pieces = |values, size| {
	var $out = []
	var $start = 0
	while $start < values.len() {
		$out = $out.concat([values.sublist({ start: $start, len: size })])
		$start = $start + size
	}
	$out
}

copies : ListMut.Cell, U64 -> List(ListMut.Cell)
copies = |cell, count| {
	var $out = []
	var $i = 0
	while $i < count {
		$out = $out.concat([cell])
		$i = $i + 1
	}
	$out
}

## Split `values` into the groups' sizes; the last group takes the rest.
partition : List(U64), List(Group) -> List({ values : List(U64), inner : [Own, Alias, Cut(U8)] })
partition = |values, groups| {
	var $out = []
	var $start = 0
	var $i = 0
	for g in groups {
		size = if ($i + 1 == groups.len()) values.len() - $start.min(values.len()) else g.size.to_u64()
		$out = $out.concat([{ values: values.sublist({ start: $start, len: size }), inner: g.inner }])
		$start = $start + size
		$i = $i + 1
	}
	$out
}

## One materialized inner list of a join: what it keeps alive and what its
## release frees.
Inner(a) : { list : List(a), keep : List(a), keep_values : List(U64), frees : U64 }

inner_list : { values : List(U64), inner : [Own, Alias, Cut(U8)] }, ListMut.Kind(a) -> Inner(a)
inner_list = |{ values, inner }, kind| {
	n = values.len()
	owns = !kind.unit and n > 0
	match inner {
		Own => { list: ListMut.build(values, kind, 0), keep: [], keep_values: [], frees: ListMut.ones(owns) }
		Alias => {
			list = ListMut.build(values, kind, 0)
			{ list, keep: list, keep_values: values, frees: 0 }
		}
		Cut(k) => {
			if n == 0 {
				{ list: [], keep: [], keep_values: [], frees: 0 }
			} else {
				prefix = ListMut.junk(values, k)
				owner = ListMut.build(prefix.concat(values), kind, 0)
				hidden = ListMut.weigh(prefix, kind.weight)
				{ list: owner.drop_first(k.to_u64()), keep: [], keep_values: [], frees: ListMut.ones(!kind.unit) + hidden }
			}
		}
	}
}

## A chunk check: every chunk equals its piece of the model.
chunks_match : List(List(a)), List(List(U64)), ListMut.Kind(a) -> Bool where [a.is_eq : a, a -> Bool]
chunks_match = |chunks, expected, kind| {
	if chunks.len() != expected.len() {
		return False
	}
	var $i = 0
	for chunk in chunks {
		piece = match expected.get($i) {
			Ok(p) => p
			Err(_) => crash "model chunk"
		}
		if ListMut.content(chunk, piece, kind) != Same {
			return False
		}
		$i = $i + 1
	}
	True
}

step! : Step, List(ListMut.Cell), List(a), ListMut.Kind(a) => ListMut.CellNext(a) where [a.is_eq : a, a -> Bool]
step! = |{ shape, op }, carried_cells, carried, kind| {
	values = ListMut.cell_values(carried_cells)
	cells = if (shape == Carried) carried_cells else ListMut.fresh_cells(values)
	{ list, keep, keep_values, info } = ListMut.prepare(shape, values, carried, kind)
	n = values.len()
	rejected = { calls: 0, released: ListMut.weigh_cells(cells, kind.weight), discarded: 0, out_block: False, lingering: 0 }
	next = match op {
		Insert(pos, v) => {
			Star.mark!(ListMut.shape_goal(shape))
			i = ListMut.resolve(pos, n)
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!("insert", || list.insert(i, fresh))
			if i <= n {
				result = value ?? crash "insert rejected an index within the list"
				new = { value: v, id: ListMut.next_id(cells) }
				expected = cells.sublist({ start: 0, len: i }).concat([new]).concat(cells.sublist({ start: i, len: n }))
				contract = {
					calls: if ((info.storage == Whole or info.storage == Unknown) and info.spare >= 1) 0 else 1,
					released: 0,
					discarded: 0,
					out_block: result.capacity() > 0,
					lingering: 0,
				}
				ListMut.check_content(result, ListMut.cell_values(expected), kind, "insert")
				ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "insert", stats)
				ListMut.footprint_mutants!(info, contract, stats)
				Star.mark!(if (i == n) "insert at end" else if (i == 0) "insert at front" else "insert inside")
				if i < n and ListMut.differ(kind, v, ListMut.at_or_crash(values, i)) {
					# Inserted one position late.
					late = ListMut.take(values, i + 1).concat([v]).concat(ListMut.skip(values, i + 1))
					if ListMut.content(result, late, kind) != WrongItem {
						crash "an insert one position late went undetected"
					}
					Star.mark!("mutant:inserted late")
				}
				{ cells: expected, list: result }
			} else {
				if value.is_ok() {
					crash "insert accepted an index past the end"
				}
				ListMut.require(ListMut.footprint_for_policy(info, { ..rejected, discarded: (kind.weight)(v) }, stats), "insert out of bounds", stats)
				Star.mark!("insert out of bounds")
				{ cells: ListMut.fresh_cells(values), list: ListMut.build(values, kind, 0) }
			}
		}
		Rev => {
			Star.mark!(ListMut.shape_goal(shape))
			{ value, stats } = Star.measure!("rev", || list.rev())
			expected = reversed(cells)
			contract = { calls: if (info.storage == Aliased and n > 0) 1 else 0, released: 0, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
			ListMut.check_content(value, ListMut.cell_values(expected), kind, "rev")
			ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "rev", stats)
			ListMut.footprint_mutants!(info, contract, stats)
			if ListMut.distinguishable(kind, values, ListMut.cell_values(expected)) {
				if ListMut.content(value, values, kind) != WrongItem {
					crash "an unreversed result went undetected"
				}
				Star.mark!("mutant:unreversed")
			}
			{ cells: expected, list: value }
		}
		Intersperse(v) => {
			Star.mark!(ListMut.shape_goal(shape))
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!("intersperse", || list.intersperse(fresh))
			sep = { value: v, id: ListMut.next_id(cells) }
			expected = interspersed(cells, sep)
			# A list shorter than two is returned as it is, dropping the separator.
			short = n < 2
			contract = { calls: if (short) 0 else 1, released: 0, discarded: if (short) (kind.weight)(v) else 0, out_block: value.capacity() > 0, lingering: 0 }
			ListMut.check_content(value, ListMut.cell_values(expected), kind, "intersperse")
			ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "intersperse", stats)
			Star.mark!(if (short) "intersperse short" else "intersperse separated")
			if n >= 1 {
				# A separator after the last element too.
				if ListMut.content(value, ListMut.cell_values(expected).concat([v]), kind) != WrongLength {
					crash "a trailing separator went undetected"
				}
				Star.mark!("mutant:trailing separator")
			}
			{ cells: expected, list: value }
		}
		ChunksOf(k) => {
			Star.mark!(ListMut.shape_goal(shape))
			size = k.to_u64()
			{ value, stats } = Star.measure!("chunks_of", || list.chunks_of(size))
			if size == 0 or n == 0 {
				if !value.is_empty() {
					crash "chunks_of produced chunks of an empty list or of size zero"
				}
				ListMut.require(ListMut.footprint_for_policy(info, rejected, stats), "chunks_of none", stats)
				ListMut.footprint_mutants!(info, rejected, stats)
				Star.mark!(if (size == 0) "chunks_of size zero" else "chunks_of empty")
			} else {
				expected = pieces(values, size)
				if !chunks_match(value, expected, kind) {
					crash "chunks_of returned the wrong chunks"
				}
				# One outer allocation; the chunks are slices that keep the
				# input's allocation and elements alive.
				live_ok =
					stats.exit_live_allocs == stats.entry_live_allocs + 1
						or OraclePolicy.when_boxy(stats.exit_live_allocs == stats.entry_live_allocs and stats.deallocs > 0, Bool.False)
				if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 1) or !live_ok or stats.deallocs > OraclePolicy.when_boxy(1, 0) {
					crash "chunks_of: ${Str.inspect(stats)}"
				}
				Star.mark!(if (n % size == 0) "chunks_of exact" else "chunks_of remainder")
				if n % size != 0 and n > size {
					# Losing the final partial chunk.
					if chunks_match(value, pieces(ListMut.take(values, n - n % size), size), kind) {
						crash "a dropped final chunk went undetected"
					}
					Star.mark!("mutant:dropped remainder")
				}
			}
			{ cells: ListMut.fresh_cells(values), list: ListMut.build(values, kind, 0) }
		}
		Repeat(k, v) => {
			count = k.to_u64()
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!("repeat", || List.repeat(fresh, count))
			fresh_info = { storage: Whole, spare: 0, had_block: False, unit: kind.unit }
			contract = { calls: if (count > 0) 1 else 0, released: 0, discarded: if (count == 0) (kind.weight)(v) else 0, out_block: value.capacity() > 0, lingering: 0 }
			expected = copies({ value: v, id: 0 }, count)
			ListMut.check_content(value, ListMut.cell_values(expected), kind, "repeat")
			ListMut.require(ListMut.footprint_for_policy(fresh_info, contract, stats), "repeat", stats)
			if value.capacity() < count {
				crash "repeat left less capacity than the length"
			}
			Star.mark!(if (count == 0) "repeat zero" else "repeat some")
			if ListMut.content(value, ListMut.cell_values(copies({ value: v, id: 0 }, count + 1)), kind) != WrongLength {
				crash "an extra repetition went undetected"
			}
			Star.mark!("mutant:extra repetition")
			{ cells: expected, list: value }
		}
		FromIter(iter_kind) => {
			Star.mark!(ListMut.shape_goal(shape))
			{ value, stats } = match iter_kind {
				Forward => Star.measure!("from_iter", || List.from_iter(list.iter()))
				Backward => Star.measure!("from_iter", || List.from_iter(list.iter_rev()))
				Unsized => Star.measure!("from_iter", || List.from_iter(list.iter().keep_if(|_| True)))
			}
			expected = if (iter_kind == Backward) reversed(values) else values
			ListMut.check_content(value, expected, kind, "from_iter")
			ListMut.check_content(list, values, kind, "from_iter input")
			# The input stays alive; the result is its only new allocation.
			# A known length sizes it exactly with one request; an unknown
			# one grows geometrically in O(log n) steps.
			unsized_limit = 64 - (U64.max(n, 1)).count_leading_zero_bits().to_u64() + 4
			limit = if (iter_kind == Unsized) unsized_limit else 1
			out = ListMut.ones(value.capacity() > 0 and !kind.unit)
			live_ok =
				stats.exit_live_allocs == stats.entry_live_allocs + out
					or OraclePolicy.when_boxy(stats.exit_live_allocs + 1 == stats.entry_live_allocs + out and stats.deallocs > 0, Bool.False)
			if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > (if (kind.unit) 0 else limit)) or !live_ok {
				crash "from_iter: ${Str.inspect(stats)}"
			}
			if iter_kind != Unsized and value.capacity() != n {
				crash "from_iter with a known length gave capacity ${value.capacity().to_str()} for ${n.to_str()} items"
			}
			Star.mark!(
				match iter_kind {
					Forward => "from_iter forward"
					Backward => "from_iter backward"
					Unsized => "from_iter unsized"
				},
			)
			if ListMut.distinguishable(kind, values, reversed(values)) {
				if ListMut.content(value, if (iter_kind == Backward) values else reversed(values), kind) != WrongItem {
					crash "iterating in the wrong direction went undetected"
				}
				Star.mark!("mutant:wrong direction")
			}
			{ cells: if (iter_kind == Backward) reversed(cells) else cells, list: value }
		}
		Join(groups, shared_outer) => {
			parts = partition(values, if (groups.is_empty()) [{ size: 0, inner: Own }] else groups)
			built = parts.map(|part| inner_list(part, kind))
			# Only the outer list (and an `Alias` group's second reference)
			# may hold an inner list during the join.
			keeps = built.map(|inner| { keep: inner.keep, keep_values: inner.keep_values })
			frees = if (shared_outer) 0 else built.fold(ListMut.ones(!built.is_empty()), |sum, inner| sum + inner.frees)
			released_slices = built.any(|inner| inner.frees > 1)
			outer = built.map(|inner| inner.list)
			alias = if (shared_outer) outer else []
			total = values.len()
			{ value, stats } = Star.measure!("join", || outer.join())
			ListMut.check_content(value, values, kind, "join")
			out = ListMut.ones(total > 0 and !kind.unit)
			live_ok =
				stats.exit_live_allocs + frees == stats.entry_live_allocs + out
					or OraclePolicy.when_boxy(stats.exit_live_allocs + frees + 1 == stats.entry_live_allocs + out and stats.deallocs > 0, Bool.False)
			if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > out) or !live_ok {
				crash "join of ${parts.len().to_str()} lists (frees ${frees.to_str()}): ${Str.inspect(stats)}"
			}
			for inner in keeps {
				ListMut.check_keep(inner.keep, inner.keep_values, kind, "join inner list")
			}
			if shared_outer {
				Star.mark!("join shared outer")
				if !chunks_match(alias, parts.map(|part| part.values), kind) {
					crash "join changed the outer list another reference holds"
				}
			}
			Star.mark!(if (parts.len() > 1) "join several" else "join one")
			if released_slices and !shared_outer {
				Star.mark!("join released slices")
			}
			nonempty = parts.keep_if(|part| !part.values.is_empty())
			if nonempty.len() >= 2 {
				swapped_groups = nonempty.rev().fold([], |acc, part| acc.concat(part.values))
				if ListMut.distinguishable(kind, swapped_groups, values) {
					if ListMut.content(value, swapped_groups, kind) != WrongItem {
						crash "joining the lists in the wrong order went undetected"
					}
					Star.mark!("mutant:reordered lists")
				}
			}
			{ cells: ListMut.fresh_cells(values), list: value }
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
	valid_step = |step|
		ListMut.valid_shape(step.shape)
			and match step.op {
				Join(groups, _) => groups.len() <= 6
				_ => Bool.True
			}
	if case.values.len() > 24 or case.steps.len() > 24 or !case.steps.all(valid_step) {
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

ten : List(U64)
ten = [10, 11, 12, 13, 14, 15, 16, 17, 18, 19]

cases : List({ name : Str, case : Case })
cases = [
	{ name: "empty", case: { values: [], steps: [Insert(Front(0), 100), Rev, Intersperse(101), ChunksOf(2), FromIter(Forward), FromIter(Unsized), Join([], False), Insert(Front(1), 102)].map(|op| { shape: Exact, op }) } },
	{ name: "single", case: { values: [7], steps: across(Intersperse(110)).concat(across(Rev)) } },
	{ name: "rev zero and one", case: { values: [], steps: across(Rev).concat([{ shape: Exact, op: Insert(Front(0), 77) }, { shape: Shared, op: Rev }, { shape: Spare(3), op: Rev }]) } },
	{ name: "insert ends", case: { values: ten, steps: across(Insert(Front(0), 120)).concat(across(Insert(Past(0), 121))).concat(across(Insert(Past(1), 122))) } },
	{ name: "rev and intersperse", case: { values: ten, steps: across(Rev).concat(across(Intersperse(130))) } },
	{ name: "chunks of nothing", case: { values: [], steps: [ChunksOf(2), ChunksOf(0)].map(|op| { shape: Exact, op }) } },
	{ name: "chunks of size zero", case: { values: ten, steps: [ChunksOf(0)].map(|op| { shape: Exact, op }).concat(across(ChunksOf(0))) } },
	{ name: "chunks", case: { values: ten, steps: [ChunksOf(0), ChunksOf(1), ChunksOf(3), ChunksOf(5), ChunksOf(7), ChunksOf(10)].map(|op| { shape: Slice(2), op }).concat(across(ChunksOf(4))) } },
	{ name: "repeat", case: { values: [1], steps: [Repeat(0, 140), Repeat(1, 141), Repeat(7, 142), Repeat(20, 145)].map(|op| { shape: Exact, op }).concat([{ shape: Carried, op: Intersperse(143) }, { shape: Carried, op: Rev }, { shape: Carried, op: Insert(Front(2), 144) }]) } },
	{ name: "from_iter", case: { values: ten, steps: across(FromIter(Forward)).concat(across(FromIter(Backward))).concat(across(FromIter(Unsized))) } },
	{ name: "join shapes", case: { values: ten, steps: [Join([{ size: 3, inner: Own }, { size: 0, inner: Cut(2) }, { size: 2, inner: Alias }, { size: 1, inner: Cut(3) }, { size: 0, inner: Own }], False), Join([{ size: 4, inner: Cut(1) }, { size: 9, inner: Alias }], True), Join([{ size: 0, inner: Own }], False)].map(|op| { shape: Exact, op }) } },
	{ name: "shared carried", case: { values: [3, 4, 5, 6], steps: [{ shape: Shared, op: Intersperse(150) }, { shape: Carried, op: Insert(Back(0), 151) }, { shape: Carried, op: Rev }, { shape: Carried, op: ChunksOf(3) }, { shape: SharedSlice(4), op: Insert(Front(1), 152) }] } },
]

property = Fuzz.target_with!({
	name: "listMutBuild",
	generator: case_gen,
	test!,
	show: Str.inspect,
	examples: cases.map(|{ name, case }| Fuzz.example({ name, revision: "1", make: || case })),
}).with_goals(
	ListMut.shape_goals.concat(ListMut.footprint_goals).concat([
		"insert",
		"rev",
		"intersperse",
		"chunks_of",
		"repeat",
		"from_iter",
		"join",
		"insert at end",
		"insert at front",
		"insert inside",
		"insert out of bounds",
		"intersperse short",
		"intersperse separated",
		"chunks_of size zero",
		"chunks_of empty",
		"chunks_of exact",
		"chunks_of remainder",
		"repeat zero",
		"repeat some",
		"from_iter forward",
		"from_iter backward",
		"from_iter unsized",
		"join shared outer",
		"join several",
		"join one",
		"join released slices",
		"mutant:inserted late",
		"mutant:unreversed",
		"mutant:trailing separator",
		"mutant:dropped remainder",
		"mutant:extra repetition",
		"mutant:wrong direction",
		"mutant:reordered lists",
	]),
)

sizes : List(U64)
sizes = [1024, 2048, 4096, 8192, 16384, 32768]

sample : U64 -> List(U64)
sample = |n| List.repeat(0.U64, n).map_with_index(|_, index| index)

target = Star.suite([
	property,
	Bench.in_place({ name: "rev", cases: sizes, setup: sample, update: |l| l.rev(), max_growth: Linear }),
	Bench.in_place({ name: "intersperse", cases: sizes, setup: sample, update: |l| l.intersperse(0), max_growth: Linear }),
	Bench.in_place({ name: "insert middle", cases: sizes, setup: |n| sample(n).reserve(1), update: |l| l.insert(l.len() // 2, 0) ?? [], max_growth: Linear }),
	Bench.workload({ name: "chunks of 8", cases: sizes, setup: sample, run: |l| l.chunks_of(8), max_growth: Linear }),
	Bench.workload({ name: "repeat", cases: sizes, setup: |n| n, run: |n| List.repeat(7.U64, n), max_growth: Linear }),
	Bench.workload({ name: "join pairs", cases: sizes, setup: |n| sample(n).chunks_of(2), run: |l| l.join(), max_growth: Linear }),
	Bench.workload({ name: "from_iter", cases: sizes, setup: sample, run: |l| List.from_iter(l.iter()), max_growth: Linear }),
])
