app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Ctx
import Verdict
import OraclePolicy

## In-place `List(U64)` builtins reached through composed delivery contexts.
## A fuzz input picks up to four contexts, the final operation, the storage
## shape and the items; the contexts carry the list from its owner to the
## operation, which is measured alone.

Op : [Set, Append, Swap, DropAt, DropSwap, Map, Sort, ReserveAppend, Update, Prepend, Replace, Clear, CondMatch, CondOr]

ops : List(Op)
ops = [Set, Append, Swap, DropAt, DropSwap, Map, Sort, ReserveAppend, Update, Prepend, Replace, Clear, CondMatch, CondOr]

op_name : Op -> Str
op_name = |op|
	match op {
		Set => "set"
		Append => "append"
		Swap => "swap"
		DropAt => "drop_at"
		DropSwap => "drop_swap"
		Map => "map"
		Sort => "sort"
		ReserveAppend => "reserve append"
		Update => "update"
		Prepend => "prepend"
		Replace => "replace"
		Clear => "clear"
		CondMatch => "cond match"
		CondOr => "cond or"
	}

Input : { steps : List(U8), fixed : U8, op : U8, shape : U8, knob : U64, items : List(U64) }

## The operation under test. Indices and values come from the knob, so they
## vary with the input but never with the context.
apply : Op, List(U64), U64 -> List(U64)
apply = |op, list, knob| {
	n = list.len()
	i = if (n == 0) 0 else knob % n
	j = if (n == 0) 0 else (knob // 7) % n
	match op {
		Set => list.set(i, knob) ?? list
		Append => list.append(knob)
		Swap => list.swap(i, j) ?? list
		DropAt => list.drop_at(i)
		DropSwap => list.drop_swap(i)
		Map => list.map(|item| item.plus_wrap(knob))
		Sort => list.sort()
		ReserveAppend => list.reserve(1).append(knob)
		Update => list.update(i, |item| item.plus_wrap(1)) ?? list
		Prepend => list.prepend(knob)
		Replace =>
			match list.replace(i, knob) {
				Ok({ list: replaced, prev }) => replaced.set(j, prev) ?? replaced
				Err(OutOfBounds) => list
			}
		Clear => list.clear()
		CondMatch => {
			var $xs = list
			for k in (0.U64).until(3) {
				res = if (knob.plus_wrap(k) % 2 == 0) Ok($xs.append(knob.plus_wrap(k))) else Err(Skip)
				$xs = match res {
					Ok(next) => next
					Err(_) => $xs
				}
			}
			$xs
		}
		CondOr => {
			var $xs = list
			for k in (0.U64).until(3) {
				res = if (knob.plus_wrap(k) % 2 == 1) Ok($xs.append(knob.plus_wrap(k))) else Err(Skip)
				$xs = res ?? $xs
			}
			$xs
		}
	}
}

## Independent reference: rebuild the expected items one at a time from the
## snapshot, never through the operation under test.
expected : Op, List(U64), U64 -> List(U64)
expected = |op, items, knob| {
	n = items.len()
	i = if (n == 0) 0 else knob % n
	j = if (n == 0) 0 else (knob // 7) % n
	at = |k| items.get(k) ?? 0
	var $out = []
	match op {
		Set | Replace | Update =>
			for k in (0.U64).until(n) {
				value =
					if op == Replace and k == j {
						at(i)
					} else if k != i {
						at(k)
					} else if op == Update {
						at(k).plus_wrap(1)
					} else {
						knob
					}
				$out = $out.append(value)
			}
		Append | ReserveAppend => {
			for k in (0.U64).until(n) {
				$out = $out.append(at(k))
			}
			$out = $out.append(knob)
		}
		Prepend => {
			$out = $out.append(knob)
			for k in (0.U64).until(n) {
				$out = $out.append(at(k))
			}
		}
		Swap =>
			for k in (0.U64).until(n) {
				source = if (k == i) j else if (k == j) i else k
				$out = $out.append(at(source))
			}
		DropAt =>
			for k in (0.U64).until(n) {
				if k != i {
					$out = $out.append(at(k))
				}
			}
		DropSwap =>
			for k in (0.U64).until(n) {
				if k + 1 < n {
					source = if (k == i) n - 1 else k
					$out = $out.append(at(source))
				}
			}
		Map =>
			for k in (0.U64).until(n) {
				$out = $out.append(at(k).plus_wrap(knob))
			}
		Sort => {
			# Insertion sort into a separate buffer.
			for k in (0.U64).until(n) {
				item = at(k)
				var $placed = []
				var $done = Bool.False
				for existing in $out {
					if !$done and item < existing {
						$placed = $placed.append(item)
						$done = Bool.True
					}
					$placed = $placed.append(existing)
				}
				$out = if ($done) $placed else $placed.append(item)
			}
		}
		Clear => {}
		CondMatch => {
			for k in (0.U64).until(n) {
				$out = $out.append(at(k))
			}
			for k in (0.U64).until(3) {
				if knob.plus_wrap(k) % 2 == 0 {
					$out = $out.append(knob.plus_wrap(k))
				}
			}
		}
		CondOr => {
			for k in (0.U64).until(n) {
				$out = $out.append(at(k))
			}
			for k in (0.U64).until(3) {
				if knob.plus_wrap(k) % 2 == 1 {
					$out = $out.append(knob.plus_wrap(k))
				}
			}
		}
	}
	$out
}

## The list's own allocations an operation may make on a unique list with
## room: the sort's scratch buffer from 32 items on.
own : Op, U64 -> U64
own = |op, n|
	match op {
		Update => OraclePolicy.when_boxy(1, 0)
		Sort => if (n >= 32) 1 else 0
		_ => 0
	}

## Whether the operation writes the list whenever it has an item, so a shared
## list must be copied.
writes : Op -> Bool
writes = |op|
	match op {
		Set | Append | Map | Update | Prepend | Replace | ReserveAppend | CondMatch | CondOr => Bool.True
		_ => Bool.False
	}

## Whether the operation adds an item and may grow a list without room.
grows : Op -> Bool
grows = |op|
	match op {
		Append | ReserveAppend | Prepend | CondMatch | CondOr => Bool.True
		_ => Bool.False
	}

## Build the items one append at a time into a fresh list of the requested
## shape. The returned list is the only reference to its allocation.
build : Verdict.Shape, List(U64) -> List(U64)
build = |shape, items| {
	n = items.len()
	match shape {
		Tight => {
			var $out = List.with_capacity(n)
			for item in items {
				$out = $out.append(item)
			}
			$out
		}
		Sliced => {
			var $out = List.with_capacity(n + 2).append(0)
			for item in items {
				$out = $out.append(item)
			}
			$out.append(0).sublist({ start: 1, len: n })
		}
		_ => {
			var $out = List.with_capacity(n + 8)
			for item in items {
				$out = $out.append(item)
			}
			$out
		}
	}
}

final! : Op, List(U64), Ctx.Env, U64 => Ctx.Out(List(U64))
final! = |op, list, env, strays| Ctx.finish!(env, strays, Star.measure!("op", || apply(op, list, env.knob)))

## Run one delivery and check every contract. `extra` is a defect step the
## mutant witnesses insert, or `[]`.
run! : Input, List(Ctx.Step) => Verdict.Report
run! = |input, extra| {
	op = ops.get(input.op.to_u64() % ops.len()) ?? Set
	shape = Verdict.shape(input.shape)
	plan = Ctx.tail(input.fixed, input.steps, extra)
	snapshot = input.items.map(|item| item)
	n = snapshot.len()
	subject = build(shape, input.items)
	alias = if (shape == Shared) subject else []
	base = Star.live_alloc_count!()
	env = { knob: input.knob, base }
	delivered = Star.measure!(
		"context",
		|| Ctx.route!(input.fixed, plan, subject, env, |list, e, st| final!(op, list, e, st)),
	)
	after = Star.live_alloc_count!()
	out = delivered.value
	if shape == Shared and alias != snapshot {
		return ChangedAlias
	}
	limit = {
		own: own(op, n),
		copy: if (n == 1 and (op == CondMatch or op == CondOr)) 2 else 1,
		in_place: OraclePolicy.allows_in_place(op != Map) and (shape == Unique or (shape == Tight and !grows(op))),
		scaffold: Ctx.scaffold_of(input.fixed, plan, input.knob),
	}
	Verdict.judge_case({
		correct: out.value == expected(op, snapshot, input.knob),
		limit,
		op: out.op,
		context: delivered.stats,
		strays: out.strays,
		settled: Verdict.is_settled(base, after, out.op),
	})
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.items.len() > 300 or input.steps.len() > 4 {
		return Fuzz.reject
	}
	op = ops.get(input.op.to_u64() % ops.len()) ?? Set
	shape = Verdict.shape(input.shape)
	report = run!(input, [])
	Verdict.require(report)
	Verdict.mark!(input.fixed, Ctx.plan(input.steps), shape)
	Star.mark!(op_name(op))
	n = input.items.len()

	# Mutant witnesses on a unique list with room that the operation writes.
	if shape == Unique and (n > 0 or grows(op)) and writes(op) and OraclePolicy.allows_in_place(op != Map) {
		if run!(input, [Leak]) != Copied {
			crash "an alias kept past the mutation went undetected"
		}
		Star.mark!("mutant:leaked alias")
		Verdict.check_late!(|{}| run!(input, [Hold]))
		changed = apply(op, input.items.map(|item| item), input.knob)
		if changed != input.items and Verdict.alias_check(changed, input.items) != ChangedAlias {
			crash "a write through a retained alias went undetected"
		}
		Star.mark!("mutant:alias write")
		want_changed = expected(op, input.items, input.knob)
		if want_changed != input.items and Verdict.result_check(input.items, want_changed) != Wrong {
			crash "an operation that returned its input unchanged went undetected"
		}
		Star.mark!("mutant:skipped op")
	}
	Fuzz.keep
}

sample : U64 -> List(U64)
sample = |n| List.repeat(0.U64, n).map_with_index(|_, k| (k * 2654435761) % 1000)

example : Str, List(U8), U8, U8, U8, U64 -> Fuzz.Example(Input)
example = |name, steps, fixed, op, shape, n| Fuzz.example({ name, revision: "1", make: || { steps, fixed, op, shape, knob: n * 3 + 1, items: sample(n) } })

## Pure churn through a box, a dying record and a closure: n updates in place
## are linear, a copy per update would be quadratic.
churn : U64 -> U64
churn = |n| {
	var $list = List.repeat(0.U64, n)
	for k in (0.U64).until(n) {
		boxed = Box.box({ items: $list, at: k })
		holder = Box.unbox(boxed)
		give = |_| holder.items
		$list = give(k).set(holder.at, k) ?? []
	}
	$list.len()
}

cond_bench_churn : List(U64) -> List(U64)
cond_bench_churn = |list| {
	n = list.len()
	var $xs = list
	for k in (0.U64).until(n) {
		res = if (k % 2 == 0) Ok($xs.append(k)) else Err(Skip)
		$xs = match res {
			Ok(next) => next
			Err(_) => $xs
		}
		res2 = if (k % 2 == 1) Ok($xs.append(k)) else Err(Skip)
		$xs = res2 ?? $xs
	}
	$xs
}

target = Star.suite([
	Fuzz.target_with!({
		name: "ctxList",
		generator: Verdict.input(Fuzz.list(Fuzz.u64, 300), |steps, fixed, op, shape, knob, items| { steps, fixed, op, shape, knob, items }),
		examples: Verdict.examples(ops.len(), example),
		test!,
		show: Str.inspect,
	}).with_goals(Verdict.goals.concat(ops.map(op_name)).concat(Verdict.mutant_goals)),
	Bench.workload({ name: "churn through contexts", cases: [256, 512, 1024, 2048, 4096, 8192], setup: |n| n, run: churn, max_growth: Linear }),
	Bench.in_place({
		name: "cond append fallback loop",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.with_capacity(2 * n + 8).concat(List.repeat(0.U64, n)),
		update: cond_bench_churn,
		max_growth: Linear,
	}),
])
