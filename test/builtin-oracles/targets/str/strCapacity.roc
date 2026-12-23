app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import StrKit

## `Str.with_capacity`, `Str.reserve` and `Str.release_excess_capacity`
## through generated sequences of reserves, releases, appends and fresh
## starts, some applied while an alias is alive. Capacity is not visible as
## a number, so the model tracks what the contracts promise about later
## allocations:
##
## * after `with_capacity(c)` or `reserve(k)`, appending up to `c` or `k`
##   bytes to the unique result allocates nothing;
## * after `release_excess_capacity` capacity equals length, so appending
##   to a unique heap result must allocate;
## * an inline string (under 24 bytes) has room up to 23 bytes;
## * reserving within known room, and releasing an inline or exact string,
##   allocate nothing; any other step copies at most once, and a step on a
##   shared string leaves the alias intact.
static_capacity : Str
static_capacity = Str.with_capacity(64)

with_capacity : U64 -> Str
with_capacity = |capacity| Str.with_capacity(capacity)

reserve : Str, U64 -> Str
reserve = |value, spare| value.reserve(spare)

release : Str -> Str
release = |value| value.release_excess_capacity()

Op : { kind : U8, arg : U8 }

Input : { text : List(U8), begin : U8, ops : List(Op) }

## What the contracts let the model know about the current string.
## `spare` is a lower bound on room for appends without allocating.
## `exact` means capacity equals length on the heap. `shared` means a
## parent or alias is still alive.
Model : { bytes : List(U8), heap : Bool, spare : U64, exact : Bool, shared : Bool }

inline_model : List(U8) -> Model
inline_model = |bytes| { bytes, heap: False, spare: 23 - bytes.len(), exact: False, shared: False }

## A fresh unique result of `n` bytes from a step that may have copied.
copied : List(U8), U64 -> Model
copied = |bytes, spare| if (bytes.len() < 24 and spare + bytes.len() <= 23) inline_model(bytes) else { bytes, heap: True, spare, exact: False, shared: False }

begin_model : List(U8), StrKit.Kind -> Model
begin_model = |bytes, kind| {
	n = bytes.len()
	match kind {
		Fresh => if (n < 24) inline_model(bytes) else { bytes, heap: True, spare: 0, exact: False, shared: False }
		Spare => { bytes, heap: True, spare: 32, exact: False, shared: False }
		Slice => if (n == 0) inline_model(bytes) else { bytes, heap: True, spare: 0, exact: False, shared: False }
		Shared => if (n < 24) inline_model(bytes) else { bytes, heap: True, spare: 0, exact: False, shared: True }
		SharedSlice => if (n == 0) inline_model(bytes) else { bytes, heap: True, spare: 0, exact: False, shared: True }
	}
}

Expectation : { limit : StrKit.Budget, must_allocate : Bool, next : Model }

## Growth for an append reserves at most twice the result, or 64 bytes.
grow : U64 -> StrKit.Budget
grow = |n| { calls: 1, bytes: (if (n < 32) 64 else 2 * n) + 8, live: 1 }

expect_reserve : Model, U64 -> Expectation
expect_reserve = |model, k| {
	n = model.bytes.len()
	if !model.shared and k <= model.spare {
		{ limit: StrKit.none, must_allocate: False, next: { ..model, exact: model.exact and k == 0 } }
	} else if n + k <= 23 {
		# Inline storage has room, and a copy that small is inline too.
		{ limit: StrKit.none, must_allocate: False, next: inline_model(model.bytes) }
	} else {
		{ limit: { calls: 1, bytes: n + k + 8, live: 1 }, must_allocate: False, next: { bytes: model.bytes, heap: True, spare: k, exact: k == 0, shared: False } }
	}
}

expect_release : Model -> Expectation
expect_release = |model| {
	n = model.bytes.len()
	if !model.heap {
		{ limit: StrKit.none, must_allocate: False, next: inline_model(model.bytes) }
	} else if n < 24 {
		# Short heap storage becomes an inline string, with no allocation.
		{ limit: StrKit.none, must_allocate: False, next: inline_model(model.bytes) }
	} else if model.exact and !model.shared {
		{ limit: StrKit.none, must_allocate: False, next: model }
	} else {
		{ limit: StrKit.copy(n), must_allocate: False, next: { bytes: model.bytes, heap: True, spare: 0, exact: True, shared: False } }
	}
}

expect_append : Model, List(U8) -> Expectation
expect_append = |model, piece| {
	n = model.bytes.len()
	m = piece.len()
	bytes = model.bytes.concat(piece)
	if !model.shared and m <= model.spare {
		next = if (model.heap) { ..model, bytes, spare: model.spare - m, exact: model.exact and m == 0 } else inline_model(bytes)
		{ limit: StrKit.none, must_allocate: False, next }
	} else {
		must = !model.shared and model.exact and model.heap and m > 0
		{ limit: if (bytes.len() < 24 and !model.heap) StrKit.none else grow(n + m), must_allocate: must, next: copied(bytes, 0) }
	}
}

expect_with_capacity : U64 -> Expectation
expect_with_capacity = |c| {
	if c < 24 {
		{ limit: StrKit.none, must_allocate: False, next: inline_model([]) }
	} else {
		{ limit: { calls: 1, bytes: c + 8, live: 1 }, must_allocate: False, next: { bytes: [], heap: True, spare: c, exact: False, shared: False } }
	}
}

## A step's diagnosis. `Unallocated` is a step that had to allocate but
## did not, which means capacity exceeded length.
Diagnosis : [Correct, WrongBytes, CorruptHolder, Unallocated, OverBudget]

diagnose : Expectation, List(U8), Star.Stats, List(U8), List(U8) -> Diagnosis
diagnose = |expected, actual, stats, holder_before, holder_after| {
	if actual != expected.next.bytes {
		WrongBytes
	} else if holder_after != holder_before {
		CorruptHolder
	} else if expected.must_allocate and stats.allocs + stats.reallocs == 0 {
		Unallocated
	} else if StrKit.over(expected.limit, stats) != Within {
		OverBudget
	} else {
		Correct
	}
}

Step : [Reserve(U64), Release, Append(List(U8)), Fresh(U64)]

step_of : Op -> { step : Step, alias : Bool }
step_of = |op| {
	alias = op.kind >= 128
	step = match op.kind % 4 {
		0 => Reserve(op.arg.to_u64())
		1 => Release
		2 => Append(StrKit.piece(op.arg))
		_ => Fresh(op.arg.to_u64() // 2)
	}
	{ step, alias }
}

run_step! : Str, Step => { value : Str, stats : Star.Stats }
run_step! = |value, step| match step {
	Reserve(k) => Star.measure!("reserve", || reserve(value, k))
	Release => Star.measure!("release_excess_capacity", || release(value))
	Append(piece) => {
		tail = StrKit.fresh(piece)
		Star.measure!("append", || value.concat(tail))
	}
	Fresh(c) => Star.measure!("with_capacity", || with_capacity(c))
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.text.len() > 512 or input.ops.len() > 16 or !StrKit.valid(input.text) {
		return Fuzz.reject
	}
	kind = StrKit.kind_of(input.begin)
	StrKit.boundary!(input.text.len())
	{ value: start, held } = StrKit.shape(input.text, kind)
	Star.mark!(StrKit.kind_name(kind))
	var $value = start
	var $model = begin_model(input.text, kind)
	var $index = 0
	for op in input.ops {
		{ step, alias } = step_of(op)
		shared = alias or $model.shared
		model = { ..$model, shared }
		expected = match step {
			Reserve(k) => expect_reserve(model, k)
			Release => expect_release(model)
			Append(piece) => expect_append(model, piece)
			Fresh(c) => expect_with_capacity(c)
		}
		before = $value
		{ value: after, stats, diagnosis, corrupt_undetected } = if alias {
			keep = before
			kept_bytes = model.bytes
			step_out = run_step!(before, step)
			diag = diagnose(expected, StrKit.bytes_of(step_out.value), step_out.stats, kept_bytes, StrKit.bytes_of(keep))
			corrupt = model.heap and diagnose(expected, StrKit.bytes_of(step_out.value), step_out.stats, kept_bytes, expected.next.bytes.append('!')) != CorruptHolder
			{ value: step_out.value, stats: step_out.stats, diagnosis: diag, corrupt_undetected: corrupt }
		} else {
			step_out = run_step!(before, step)
			diag = diagnose(expected, StrKit.bytes_of(step_out.value), step_out.stats, [], [])
			{ value: step_out.value, stats: step_out.stats, diagnosis: diag, corrupt_undetected: False }
		}
		if diagnosis != Correct {
			crash "step ${$index.to_str()} ${Str.inspect(step)} (alias ${Str.inspect(alias)}) on ${Str.inspect(model)}: ${Str.inspect(diagnosis)}, got ${Str.inspect(StrKit.bytes_of(after))}, stats ${Str.inspect(stats)}"
		}
		match step {
			Reserve(k) => {
				Star.mark!(if (expected.limit.calls == 0) "reserve within room" else "reserve grows")
				if model.shared and model.heap {
					Star.mark!("shared reserve")
				}
				if k > 0 and expected.limit.calls == 0 and model.heap {
					Star.mark!("heap reserve within room")
				}
			}
			Release => {
				Star.mark!(if (expected.limit.calls == 0) "release without copy" else "release copies")
				if model.heap and model.bytes.len() < 24 {
					Star.mark!("release to inline")
				}
			}
			Append(piece) => {
				if expected.must_allocate {
					Star.mark!("append after release allocates")
				}
				if expected.limit.calls == 0 and model.heap and !piece.is_empty() {
					Star.mark!("append into reserved room")
				}
			}
			Fresh(c) => {
				Star.mark!(if (c < 24) "with_capacity inline" else "with_capacity heap")
			}
		}
		if alias {
			Star.mark!("alias step")
			if corrupt_undetected {
				crash "a write through the alias went undetected"
			}
			if model.heap and model.bytes.len() > 0 {
				Star.mark!("mutant:write through alias")
			}
		}
		$value = after
		$model = expected.next
		$index = $index + 1
	}
	if !StrKit.holder_intact(held) {
		crash "the starting shape's parent or alias changed"
	}
	if StrKit.bytes_of($value) != $model.bytes {
		crash "the final string differs from the model"
	}
	controls!($model)
	capacity_edge_probes!(input)
	Fuzz.keep
}

## The model's two capacity facts must each catch the defect they exist
## for, measured on real strings.
controls! : Model => {}
controls! = |model| {
	n = model.bytes.len()
	if n >= 24 {
		# A reserve that ignored its argument leaves no room: the append that
		# the model allows for free then allocates.
		exact = StrKit.fresh(model.bytes).release_excess_capacity()
		piece = [0x21]
		tail = StrKit.fresh(piece)
		grown = Star.measure!("unreserved append control", || exact.concat(tail))
		unreserved = { bytes: model.bytes, heap: True, spare: 8, exact: False, shared: False }
		if diagnose(expect_append(unreserved, piece), StrKit.bytes_of(grown.value), grown.stats, [], []) != OverBudget {
			crash "a reserve without room went undetected"
		}
		Star.mark!("mutant:reserve ignores size")
		# A release that kept its capacity lets the append through for free.
		roomy = StrKit.fresh(model.bytes).reserve(8)
		free = Star.measure!("retained capacity control", || roomy.concat(tail))
		released = { bytes: model.bytes, heap: True, spare: 0, exact: True, shared: False }
		if diagnose(expect_append(released, piece), StrKit.bytes_of(free.value), free.stats, [], []) != Unallocated {
			crash "a release that kept capacity went undetected"
		}
		Star.mark!("mutant:release keeps capacity")
	}
	StrKit.resource_controls!(StrKit.none, n)
}

## Literals are static data: reserving or releasing copies them once and
## never writes into them.
literal! : {} => {}
literal! = |{}| {
	source = "a static literal that lives on the heap"
	snapshot = StrKit.bytes_of(source)
	n = snapshot.len()
	grown = Star.measure!("reserve literal", || reserve(source, 16))
	shrunk = Star.measure!("release literal", || release(source))
	if StrKit.bytes_of(grown.value) != snapshot or StrKit.bytes_of(shrunk.value) != snapshot or StrKit.bytes_of(source) != snapshot {
		crash "reserving or releasing a literal changed it"
	}
	StrKit.check_budget("reserve literal", { calls: 1, bytes: n + 16 + 8, live: 1 }, grown.stats)
	StrKit.check_budget("release literal", StrKit.copy(n), shrunk.stats)
	room = grown.value
	tail = StrKit.fresh(List.repeat('!', 16))
	filled = Star.measure!("fill reserved literal copy", || room.concat(tail))
	StrKit.check_budget("fill reserved literal copy", StrKit.none, filled.stats)
	# No-op `reserve(0)` on a static literal must not break CoW (`result_unique`).
	noop_lit = source.reserve(0)
	mutated_lit = noop_lit.with_ascii_uppercased().concat("!")
	if StrKit.bytes_of(source) != snapshot or StrKit.bytes_of(mutated_lit) != snapshot.map(StrKit.upper_byte).append('!') {
		crash "reserve(0) on a static literal corrupted it"
	}
	Star.mark!("static literal")
}

## Static `Str.with_capacity(N)` keeps its recorded capacity on the first
## runtime CoW copy (`design.md` "Static Lists And Strings Keep Their Capacity"),
## and no-op `reserve(0)` preserves aliases on shared/spare/slice inputs.
capacity_edge_probes! : Input => {}
capacity_edge_probes! = |input| {
	if input.text.is_empty() and input.ops.is_empty() {
		# Derive counts from the runtime input length (`0`) so CTFE does not
		# evaluate the intentionally overflowing capacity at compile time.
		runtime_zero = input.text.len()
		huge_cap = U64.highest - 8 - runtime_zero
		huge_reserve = I64.highest.to_u64_wrap() - runtime_zero
		runtime_one = StrKit.fresh("a".to_utf8().concat(input.text))
		runtime_heap = StrKit.fresh("a heap string that is forty bytes long".to_utf8().concat(input.text))
		Star.expect_crash!("with_capacity U64.highest - 8", || Str.with_capacity(huge_cap))
		Star.expect_crash!("reserve I64.highest non-empty", || runtime_one.reserve(huge_reserve))
		Star.expect_crash!("reserve I64.highest heap", || runtime_heap.reserve(huge_reserve))
		Star.mark!("capacity overflow crash probes")
	}

	read_static = Star.measure!("read static with_capacity", || static_capacity.count_utf8_bytes())
	StrKit.check_budget("read static with_capacity", StrKit.none, read_static.stats)
	if read_static.value != 0 {
		crash "static_capacity was not empty"
	}
	fill_a = List.repeat((input.begin % 26) + 'a', 32)
	fill_b = List.repeat((((input.begin % 26) + 1) % 26) + 'a', 32)
	tail_a = StrKit.fresh(fill_a)
	tail_b = StrKit.fresh(fill_b)
	w1 = Star.start_measure!("static with_capacity CoW")
	first = static_capacity.concat(tail_a)
	s1 = w1.finish!()
	StrKit.check_budget("static with_capacity CoW", { calls: 1, bytes: 64 + 8, live: 1 }, s1)
	w2 = Star.start_measure!("static with_capacity preserved")
	second = first.concat(tail_b)
	s2 = w2.finish!()
	StrKit.check_budget("static with_capacity preserved", StrKit.none, s2)
	if StrKit.bytes_of(static_capacity) != [] or StrKit.bytes_of(second) != fill_a.concat(fill_b) {
		crash "static with_capacity(64) CoW lost bytes or mutated static data"
	}
	unpreserved = Star.measure!("unpreserved capacity control", || StrKit.fresh(fill_a).concat(tail_b))
	if StrKit.over(StrKit.none, unpreserved.stats) == Within {
		crash "losing static capacity on CoW went undetected"
	}
	Star.mark!("static with_capacity CoW")
	Star.mark!("mutant:static capacity lost")

	if input.text.len() >= 24 {
		# Shared spare-capacity string + reserve(0) -> immediate in-place ops.
		spare_shared = Str.with_capacity(input.text.len() + 32).concat(StrKit.fresh(input.text))
		kept_spare = spare_shared
		after_zero = spare_shared.reserve(0)
		mutated_spare = after_zero.with_ascii_uppercased().concat("!")
		if StrKit.bytes_of(kept_spare) != input.text or StrKit.bytes_of(mutated_spare) != input.text.map(StrKit.upper_byte).append('!') {
			crash "reserve(0) on shared spare string mutated alias"
		}
		{ owner, slice } = StrKit.window(input.text)
		owner_snap = StrKit.bytes_of(owner)
		mutated_slice = slice.reserve(0).with_ascii_uppercased().concat("!")
		if StrKit.bytes_of(owner) != owner_snap or StrKit.bytes_of(mutated_slice) != input.text.map(StrKit.upper_byte).append('!') {
			crash "reserve(0) on shared slice mutated parent"
		}
		Star.mark!("noop reserve alias")
	}
}

property! : Input => Fuzz.Outcome
property! = |input| {
	outcome = test!(input)
	literal!({})
	outcome
}

mk : U8, U8 -> Op
mk = |kind, arg| { kind, arg }

ex : Str, Str, U8, List(Op) -> Fuzz.Example(Input)
ex = |name, text, begin, ops| Fuzz.example({ name, revision: "1", make: || { text: text.to_utf8(), begin, ops } })

long : Str
long = "a heap string that is exactly forty bytes"

property = Fuzz.target_with!({
	name: "strCapacity",
	generator: { text: StrKit.text(24), begin: Fuzz.u8, ops: Fuzz.list({ kind: Fuzz.u8, arg: Fuzz.u8 }.Fuzz, 12) }.Fuzz,
	examples: [
		ex("empty", "", 0, []),
		ex("with_capacity then fill", "", 0, [mk(3, 120), mk(2, 22), mk(2, 22), mk(2, 22)]),
		ex("with_capacity inline", "", 0, [mk(3, 46), mk(2, 21), mk(2, 21)]),
		ex("reserve then append", long, 0, [mk(0, 40), mk(2, 22), mk(2, 21), mk(2, 16)]),
		ex("release then append", long, 1, [mk(1, 0), mk(2, 0)]),
		ex("release spare", long, 1, [mk(1, 0), mk(1, 0)]),
		ex("reserve within spare", long, 1, [mk(0, 10), mk(2, 22), mk(0, 12), mk(2, 21)]),
		ex("release short heap", "short", 1, [mk(1, 0), mk(2, 0)]),
		ex("release slice", long, 2, [mk(1, 0), mk(2, 16)]),
		ex("reserve zero on slice", long, 2, [mk(0, 0), mk(0, 0)]),
		ex("reserve slice", long, 2, [mk(0, 10), mk(2, 21), mk(2, 21)]),
		ex("shared reserve", long, 3, [mk(0, 8), mk(2, 21)]),
		ex("shared release", long, 4, [mk(1, 0), mk(2, 1)]),
		ex("alias steps", long, 0, [mk(128, 4), mk(129, 0), mk(130, 16), mk(131, 60)]),
		ex("inline limit", "abcdefghijklmnopqrstuvw", 0, [mk(0, 0), mk(2, 0), mk(1, 0)]),
		ex("inline reserve", "abc", 0, [mk(0, 20), mk(2, 22), mk(0, 1)]),
		ex("release empty spare", "", 1, [mk(1, 0), mk(2, 1)]),
		ex("reserve of a shared empty heap string", "", 0, [mk(3, 80), mk(128, 0), mk(3, 80), mk(128, 30), mk(3, 80), mk(129, 0)]),
		ex("release after growth", long, 0, [mk(2, 22), mk(2, 22), mk(1, 0), mk(2, 1)]),
	],
	test!: property!,
	show: Str.inspect,
}).with_goals(
	StrKit.boundary_goals.concat(StrKit.shape_goals).concat([
		"static literal",
		"capacity overflow crash probes",
		"static with_capacity CoW",
		"noop reserve alias",
		"reserve within room",
		"heap reserve within room",
		"reserve grows",
		"shared reserve",
		"release without copy",
		"release copies",
		"release to inline",
		"append after release allocates",
		"append into reserved room",
		"with_capacity inline",
		"with_capacity heap",
		"alias step",
		"mutant:write through alias",
		"mutant:reserve ignores size",
		"mutant:release keeps capacity",
		"mutant:static capacity lost",
		"mutant:extra copy",
	]),
)

target = Star.suite([
	property,
	Bench.workload({ name: "with capacity then fill", cases: StrKit.sizes, setup: |n| (n, StrKit.sample(n)), run: |(n, text)| with_capacity(n).concat(text), max_growth: Linear }),
	Bench.in_place({ name: "reserve unique", cases: StrKit.sizes, setup: StrKit.sample, update: |s| reserve(s, s.count_utf8_bytes()), max_growth: Linear }),
	Bench.in_place({ name: "release spare", cases: StrKit.sizes, setup: |n| Str.with_capacity(2 * n).concat(StrKit.sample(n)), update: release, max_growth: Linear }),
])
