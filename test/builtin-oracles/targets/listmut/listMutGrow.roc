app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import ListMut
import OraclePolicy

## Growth and capacity: `List.append`, `append_if_ok`, `prepend`,
## `prepend_if_ok`, `reserve`, `release_excess_capacity`, `with_capacity` and
## `capacity`. A unique list with room appends and prepends in place, and a
## unique seamless slice prepends into the slot before its window. A growing
## append grows the capacity geometrically; `reserve` grows it to exactly
## the length plus the request, and does nothing to a unique list that
## already has the room; `release_excess_capacity` leaves exactly the
## length; `with_capacity` reserves exactly what it is given. Lists of the
## zero-sized `{}` never allocate.
Op : [
	Append(U64),
	AppendIfOk(U64, Bool),
	Prepend(U64),
	PrependIfOk(U64, Bool),
	Reserve(U8),
	Release,
	WithCapacity(U8),
]

Step : { shape : ListMut.Shape, op : Op }

Case : { values : List(U64), steps : List(Step) }

op_gen : Fuzz.Generator(Op)
op_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 6)
	{ value: v, state: state2 } = state1.u64_in_inclusive_range(100, 199)
	{ value: flag, state: state3 } = state2.u64_in_inclusive_range(0, 3)
	{ value: amount, state: state4 } = state3.u64_in_inclusive_range(0, 40)
	ok = flag != 0
	k = amount.to_u8_wrap()
	op = match kind {
		0 => Append(v)
		1 => AppendIfOk(v, ok)
		2 => Prepend(v)
		3 => PrependIfOk(v, ok)
		4 => Reserve(k)
		5 => Release
		_ => WithCapacity(k)
	}
	{ value: op, state: state4 }
}

case_gen : Fuzz.Generator(Case)
case_gen = {
	values: ListMut.values_gen,
	steps: Fuzz.list(Fuzz.map2(ListMut.shape_gen, op_gen, |shape, op| { shape, op }), 8),
}.Fuzz

## Room for one more element in a list that owns its allocation (or may).
has_room : ListMut.Info -> Bool
has_room = |info| match info.storage {
	Whole | Unknown => info.spare >= 1
	_ => False
}

## A growing append steps the capacity geometrically, by at least half the
## length, so a loop of appends stays linear. Zero-sized elements only need
## the length.
grown_enough : U64, U64, Bool -> Bool
grown_enough = |n, capacity, unit| capacity >= n + 1 and (unit or capacity >= n + n // 2)

## Check an append of `v` that produced `value`.
appended! : ListMut.Info, List(U64), U64, List(a), Star.Stats, ListMut.Kind(a), Str => ListMut.Next(a) where [a.is_eq : a, a -> Bool]
appended! = |info, values, v, value, stats, kind, label| {
	n = values.len()
	expected = values.concat([v])
	contract = { calls: if (has_room(info)) 0 else 1, released: 0, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
	ListMut.require(ListMut.footprint_for_policy(info, contract, stats), label, stats)
	ListMut.check_content(value, expected, kind, label)
	if stats.allocs + stats.reallocs > 0 or (kind.unit and info.spare == 0) {
		if !grown_enough(n, value.capacity(), kind.unit) {
			crash "${label} grew the capacity from ${(n + info.spare).to_str()} to only ${value.capacity().to_str()} for ${(n + 1).to_str()} items"
		}
		Star.mark!("${label} grew")
		if !kind.unit and n >= 4 {
			# Growing by exactly one slot makes a loop of appends quadratic.
			if grown_enough(n, n + 1, False) {
				crash "growth by one slot went undetected"
			}
			Star.mark!("mutant:arithmetic growth")
		}
	} else {
		Star.mark!("${label} in place")
	}
	ListMut.footprint_mutants!(info, contract, stats)
	if n >= 1 and ListMut.differ(kind, ListMut.at_or_crash(values, 0), v) {
		# The item placed at the wrong end.
		if ListMut.content(value, [v].concat(values), kind) != WrongItem {
			crash "an append at the wrong end went undetected"
		}
		Star.mark!("mutant:wrong end")
	}
	{ values: expected, list: value }
}

prepended! : ListMut.Info, List(U64), U64, List(a), Star.Stats, ListMut.Kind(a), Str => ListMut.Next(a) where [a.is_eq : a, a -> Bool]
prepended! = |info, values, v, value, stats, kind, label| {
	n = values.len()
	expected = [v].concat(values)
	# Reusing a slice releases the element in the overwritten slot.
	# Replacement already counts that element in the whole hidden prefix.
	{ calls, released } = match info.storage {
		Window({ before, .. }) => { calls: 0, released: if (stats.allocs == 0) before else 0 }
		_ => { calls: if (has_room(info)) 0 else 1, released: 0 }
	}
	contract = { calls, released, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
	ListMut.require(ListMut.footprint_for_policy(info, contract, stats), label, stats)
	ListMut.check_content(value, expected, kind, label)
	if value.capacity() < n + 1 {
		crash "${label} left less capacity than the length"
	}
	Star.mark!(if (stats.allocs + stats.reallocs > 0) "${label} grew" else "${label} in place")
	match info.storage {
		Window(_) => Star.mark!("${label} into slice front")
		_ => {}
	}
	if n >= 1 and ListMut.differ(kind, ListMut.at_or_crash(values, n - 1), v) {
		if ListMut.content(value, values.concat([v]), kind) != WrongItem {
			crash "a prepend at the wrong end went undetected"
		}
		Star.mark!("mutant:wrong end")
	}
	{ values: expected, list: value }
}

## A skipped `Err` returns the list as it was.
unchanged! : ListMut.Info, List(U64), List(a), Star.Stats, ListMut.Kind(a), Str => ListMut.Next(a) where [a.is_eq : a, a -> Bool]
unchanged! = |info, values, value, stats, kind, label| {
	contract = { calls: 0, released: 0, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
	ListMut.require(ListMut.footprint_for_policy(info, contract, stats), label, stats)
	ListMut.check_content(value, values, kind, label)
	if value.capacity() != values.len() + info.spare {
		crash "${label} changed the capacity of a list it left unchanged"
	}
	Star.mark!(label)
	{ values, list: value }
}

step! : Step, List(U64), List(a), ListMut.Kind(a) => ListMut.Next(a) where [a.is_eq : a, a -> Bool]
step! = |{ shape, op }, values, carried, kind| {
	{ list, keep, keep_values, info } = ListMut.prepare(shape, values, carried, kind)
	Star.mark!(ListMut.shape_goal(shape))
	n = values.len()
	next = match op {
		Append(v) => {
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!("append", || list.append(fresh))
			appended!(info, values, v, value, stats, kind, "append")
		}
		AppendIfOk(v, ok) => {
			item = if (ok) Ok((kind.make)(v)) else Err(Skipped)
			{ value, stats } = Star.measure!("append_if_ok", || list.append_if_ok(item))
			if ok {
				appended!(info, values, v, value, stats, kind, "append_if_ok")
			} else {
				unchanged!(info, values, value, stats, kind, "append_if_ok skipped")
			}
		}
		Prepend(v) => {
			fresh = (kind.make)(v)
			{ value, stats } = Star.measure!("prepend", || list.prepend(fresh))
			prepended!(info, values, v, value, stats, kind, "prepend")
		}
		PrependIfOk(v, ok) => {
			item = if (ok) Ok((kind.make)(v)) else Err(Skipped)
			{ value, stats } = Star.measure!("prepend_if_ok", || list.prepend_if_ok(item))
			if ok {
				prepended!(info, values, v, value, stats, kind, "prepend_if_ok")
			} else {
				unchanged!(info, values, value, stats, kind, "prepend_if_ok skipped")
			}
		}
		Reserve(k) => {
			extra = k.to_u64()
			# A measurement closure can keep a second reference to
			# the list, changing the capacity contract being tested.
			window = Star.start_measure!("reserve")
			value = list.reserve(extra)
			stats = window.finish!()
			# A unique list with the room does nothing; anything else grows to
			# exactly the length plus the request. A list of zero-sized items
			# holds no allocation, so an alias cannot share one, and its room
			# is its own.
			room = (info.storage != Aliased or info.unit) and info.spare >= extra
			contract = { calls: if (room) 0 else 1, released: 0, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
			ListMut.require(ListMut.direct_footprint(info, contract, stats), "reserve", stats)
			ListMut.check_content(value, values, kind, "reserve")
			want = if (room) n + info.spare else n + extra
			if value.capacity() != want {
				crash "reserve(${extra.to_str()}) of ${n.to_str()} items with ${info.spare.to_str()} spare gave capacity ${value.capacity().to_str()}, expected ${want.to_str()}"
			}
			Star.mark!(if (room) "reserve had room" else "reserve grew")
			if !room and extra > 0 {
				# Rounding the request up to a growth step.
				if value.capacity() == n + extra + 1 or want == value.capacity() + 1 {
					crash "rounding a reservation up went undetected"
				}
				Star.mark!("mutant:rounded reservation")
			}
			ListMut.direct_mutants!(info, contract, stats)
			{ values, list: value }
		}
		Release => {
			{ value, stats } = Star.measure!("release_excess_capacity", || list.release_excess_capacity())
			tight = info.storage == Whole and info.spare == 0
			contract = { calls: if (tight or n == 0) 0 else 1, released: 0, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
			ListMut.require(ListMut.footprint_for_policy(info, contract, stats), "release_excess_capacity", stats)
			ListMut.check_content(value, values, kind, "release_excess_capacity")
			if value.capacity() != n {
				crash "release_excess_capacity of ${n.to_str()} items left capacity ${value.capacity().to_str()}"
			}
			Star.mark!(if (info.spare > 0) "release trimmed" else "release tight")
			if info.spare > 0 {
				# Returning the list untouched.
				if value.capacity() == n + info.spare {
					crash "an untrimmed list went undetected"
				}
				Star.mark!("mutant:kept excess")
			}
			{ values, list: value }
		}
		WithCapacity(k) => {
			want = k.to_u64()
			window = Star.start_measure!("with_capacity")
			value = List.with_capacity(want)
			stats = window.finish!()
			fresh_info = { storage: Whole, spare: 0, had_block: False, unit: kind.unit }
			contract = { calls: if (want > 0) 1 else 0, released: 0, discarded: 0, out_block: value.capacity() > 0, lingering: 0 }
			ListMut.require(ListMut.direct_footprint(fresh_info, contract, stats), "with_capacity", stats)
			ListMut.check_content(value, [], kind, "with_capacity")
			if value.capacity() != want {
				crash "with_capacity(${want.to_str()}) gave capacity ${value.capacity().to_str()}"
			}
			Star.mark!(if (want == 0) "with_capacity zero" else "with_capacity nonzero")
			{ values: [], list: value }
		}
	}
	if next.list.capacity() < next.list.len() {
		crash "capacity below the length"
	}
	ListMut.check_keep(keep, keep_values, kind, "retained reference")
	if info.storage == Aliased {
		ListMut.alias_mutant!(keep, keep_values, kind)
	}
	next
}

static_fn_cap : List((I64 -> I64))
static_fn_cap = List.with_capacity(7)

static_fn_cap_zero : List((I64 -> I64))
static_fn_cap_zero = List.with_capacity(0)

static_cap_u64 : List(U64)
static_cap_u64 = List.with_capacity(14)

with_cap_u8 : U64 -> List(U8)
with_cap_u8 = |c| List.with_capacity(c)

static_and_overflow_probes! : U64 => {}
static_and_overflow_probes! = |salt| {
	keep_static = |xs| if (salt == 999999999) [] else xs
	# #13718: top-level List((I64 -> I64)) with_capacity
	if !keep_static(static_fn_cap).is_empty() or keep_static(static_fn_cap).capacity() != 7 or !keep_static(static_fn_cap_zero).is_empty() or keep_static(static_fn_cap_zero).capacity() != 0 {
		crash "static fn with_capacity wrong len or capacity"
	}
	delta = salt.to_i64_wrap()
	fn_list = static_fn_cap.append(|x| x + delta).append(|x| x * 2 + delta)
	if fn_list.capacity() != 7 or fn_list.map(|f| f(10)) != [10 + delta, 20 + delta] or !keep_static(static_fn_cap).is_empty() {
		crash "static fn with_capacity append/map failed"
	}
	Star.mark!("static fn with_capacity")

	# RM+D #6: static List.with_capacity(14) preserves capacity on CoW
	cow = static_cap_u64.append(salt + 1)
	if cow.capacity() != 14 or cow != [salt + 1] or !keep_static(static_cap_u64).is_empty() or keep_static(static_cap_u64).capacity() != 14 {
		crash "static List.with_capacity(14) CoW failed"
	}
	w = Star.start_measure!("static cap cow fill")
	var $filled = cow
	var $i = 1
	while $i < 14 {
		$filled = $filled.append(salt + $i + 1)
		$i = $i + 1
	}
	stats = w.finish!()
	if $filled.len() != 14 or $filled.capacity() != 14 or OraclePolicy.lss_violated(stats.allocs + stats.reallocs != 0) {
		crash "filling static_cap_u64 CoW copy allocated: ${Str.inspect(stats)}"
	}
	Star.mark!("static cap cow")

	# #13448: non-ZST huge with_capacity / repeat overflow probes (never ZST List.repeat({}, U64.highest))
	# Derive `huge` and `byte` from runtime `salt` so CTFE does not reject at compile time.
	huge = U64.highest - 8 - (salt % 2)
	byte = (salt % 2).to_u8_wrap()
	Star.expect_crash!("with_capacity overflow u8", || with_cap_u8(huge))
	Star.expect_crash!("repeat overflow u8", || List.repeat(byte, huge))
	Star.mark!("overflow probes")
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
	if case.values.is_empty() {
		Star.expect_no_leaks!(|| static_and_overflow_probes!(case.steps.len()))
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

chained : List(Op) -> List(Step)
chained = |ops| ops.map(|op| { shape: Carried, op })

cases : List({ name : Str, case : Case })
cases = [
	{ name: "empty", case: { values: [], steps: across(Append(100)).concat(across(Prepend(101))) } },
	{ name: "empty reserve", case: { values: [], steps: across(Reserve(0)).concat(across(Reserve(5))).concat(across(Release)) } },
	{ name: "reserve of a shared empty list with capacity", case: { values: [], steps: [{ shape: SharedSpare(4), op: Reserve(0) }, { shape: SharedSpare(4), op: Reserve(3) }, { shape: SharedSpare(4), op: Reserve(4) }, { shape: SharedSpare(4), op: Release }] } },
	{ name: "append every shape", case: { values: ten, steps: across(Append(110)).concat(across(AppendIfOk(111, True))).concat(across(AppendIfOk(112, False))) } },
	{ name: "prepend every shape", case: { values: ten, steps: across(Prepend(120)).concat(across(PrependIfOk(121, True))).concat(across(PrependIfOk(122, False))) } },
	{ name: "reserve every shape", case: { values: ten, steps: across(Reserve(0)).concat(across(Reserve(1))).concat(across(Reserve(40))) } },
	{ name: "release every shape", case: { values: ten, steps: across(Release).concat([{ shape: Spare(20), op: Release }]) } },
	{ name: "with_capacity", case: { values: [1], steps: [WithCapacity(0), WithCapacity(1), WithCapacity(40)].map(|op| { shape: Exact, op }).concat(chained([Append(130), Release])) } },
	{ name: "fill spare", case: { values: [1, 2, 3], steps: [{ shape: Spare(3), op: Append(140) }].concat(chained([Append(141), Prepend(142), Append(143), Append(144), Prepend(145)])) } },
	{ name: "reserve then fill", case: { values: [], steps: chained([Reserve(3), Append(150), AppendIfOk(151, True), Prepend(152), Append(153), Reserve(0), Release, Release]) } },
	{ name: "slice front", case: { values: [4, 5, 6], steps: [{ shape: Slice(3), op: Prepend(160) }].concat(chained([Prepend(161), Prepend(162), Prepend(163), Append(164)])) } },
	{ name: "grow from tight", case: { values: ten.concat(ten), steps: [{ shape: Exact, op: Append(170) }, { shape: Shared, op: Append(171) }, { shape: SharedSlice(2), op: Append(172) }, { shape: Exact, op: Prepend(173) }] } },
]

property = Fuzz.target_with!({
	name: "listMutGrow",
	generator: case_gen,
	test!,
	show: Str.inspect,
	examples: cases.map(|{ name, case }| Fuzz.example({ name, revision: "1", make: || case })),
}).with_goals(
	ListMut.shape_goals.concat(ListMut.footprint_goals.drop_if(|goal| goal == "mutant:kept released element")).concat([
		"append",
		"append_if_ok",
		"prepend",
		"prepend_if_ok",
		"reserve",
		"release_excess_capacity",
		"with_capacity",
		"append grew",
		"append in place",
		"append_if_ok grew",
		"append_if_ok in place",
		"append_if_ok skipped",
		"prepend grew",
		"prepend in place",
		"prepend into slice front",
		"prepend_if_ok grew",
		"prepend_if_ok in place",
		"prepend_if_ok skipped",
		"reserve had room",
		"reserve grew",
		"release trimmed",
		"release tight",
		"with_capacity zero",
		"with_capacity nonzero",
		"static fn with_capacity",
		"static cap cow",
		"overflow probes",
		"mutant:arithmetic growth",
		"mutant:wrong end",
		"mutant:rounded reservation",
		"mutant:kept excess",
	]),
)

sizes : List(U64)
sizes = [1024, 2048, 4096, 8192, 16384, 32768]

## n appends to an empty list: linear only if growth is geometric.
append_n : U64 -> List(U64)
append_n = |n| {
	var $out = []
	for i in (0.U64).until(n) {
		$out = $out.append(i)
	}
	$out
}

## Pop the front, then prepend into the freed slot: O(1) per step on a
## unique list.
pop_push : List(U64) -> List(U64)
pop_push = |list| {
	var $out = list
	for i in (0.U64).until(list.len()) {
		$out = $out.drop_first(1).prepend(i)
	}
	$out
}

target = Star.suite([
	property,
	Bench.workload({ name: "append from empty", cases: sizes, setup: |n| n, run: append_n, max_growth: Linear }),
	Bench.workload({ name: "reserve then append", cases: sizes, setup: |n| n, run: |n| (0.U64).until(n).fold(List.with_capacity(0).reserve(n), |acc, i| acc.append(i)), max_growth: Linear }),
	Bench.in_place({ name: "pop then prepend", cases: sizes, setup: |n| List.repeat(1.U64, n), update: pop_push, max_growth: Linear }),
	Bench.in_place({ name: "release excess", cases: sizes, setup: |n| List.repeat(1.U64, n).reserve(n), update: |l| l.release_excess_capacity(), max_growth: Linear }),
])
