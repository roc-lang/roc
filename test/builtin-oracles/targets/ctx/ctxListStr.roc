app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Ctx
import Verdict

## In-place `List(Str)` builtins reached through composed delivery contexts.
## The items are heap strings with spare capacity, so `update` and `map` can
## also rewrite each uniquely owned item in place. A replacement item is
## built before delivery and travels with the final operation.

Op : [Set, Append, Swap, DropAt, DropSwap, Update, Map, Sort, Prepend, Clear, BorrowAcross]

ops : List(Op)
ops = [Set, Append, Swap, DropAt, DropSwap, Update, Map, Sort, Prepend, Clear, BorrowAcross]

op_name : Op -> Str
op_name = |op|
	match op {
		Set => "set"
		Append => "append"
		Swap => "swap"
		DropAt => "drop_at"
		DropSwap => "drop_swap"
		Update => "update"
		Map => "map"
		Sort => "sort"
		Prepend => "prepend"
		Clear => "clear"
		BorrowAcross => "borrow across append"
	}

Input : { steps : List(U8), fixed : U8, op : U8, shape : U8, knob : U64, words : List(U8) }

## Item `k` of the subject: a heap string of 24 to 39 bytes with room for 8
## more, built from the word byte.
item : U8 -> Str
item = |byte| {
	len = 24 + (byte % 16).to_u64()
	letter = if (byte % 2 == 0) "a" else "Q"
	Str.with_capacity(len + 8).concat(letter.repeat(len))
}

## The bytes item `byte` holds, independent of the string operations.
item_bytes : U8 -> List(U8)
item_bytes = |byte| List.repeat(if (byte % 2 == 0) 'a' else 'Q', 24 + (byte % 16).to_u64())

fresh_bytes : List(U8)
fresh_bytes = List.repeat('z', 30)

apply : Op, List(Str), Str, U64 -> List(Str)
apply = |op, list, fresh, knob| {
	n = list.len()
	i = if (n == 0) 0 else knob % n
	j = if (n == 0) 0 else (knob // 7) % n
	match op {
		Set => list.set(i, fresh) ?? list
		Append => list.append(fresh)
		Swap => list.swap(i, j) ?? list
		DropAt => list.drop_at(i)
		DropSwap => list.drop_swap(i)
		Update => list.update(i, |text| text.concat("-x")) ?? list
		Map => list.map(|text| text.with_ascii_lowercased())
		Sort => list.sort_with(|a, b| a.count_utf8_bytes().order_relative_to(b.count_utf8_bytes()))
		Prepend => list.prepend(fresh)
		Clear => list.clear()
		BorrowAcross => {
			# The first item is read before the append and used after it. If
			# borrow inference keeps that read borrowed from the list, the
			# borrow's lifetime extends past the append, a uniqueness-checked
			# mutation of its lender, and forces the copy path. design.md "In-Place
			# Mutation Interaction" documents this as the one accepted
			# limitation, so `copy` allows one copy here even for a unique list.
			head = list.first() ?? ""
			grown = list.append(fresh)
			if (head.count_utf8_bytes() == U64.highest) grown.drop_last(1) else grown
		}
	}
}

lower : List(U8) -> List(U8)
lower = |bytes| bytes.map(|b| if (b >= 'A' and b <= 'Z') b + 32 else b)

expected : Op, List(List(U8)), U64 -> List(List(U8))
expected = |op, items, knob| {
	n = items.len()
	i = if (n == 0) 0 else knob % n
	j = if (n == 0) 0 else (knob // 7) % n
	at = |k| items.get(k) ?? []
	var $out = []
	match op {
		Set | Update =>
			for k in (0.U64).until(n) {
				value = if (k != i) at(k) else if (op == Set) fresh_bytes else at(k).append('-').append('x')
				$out = $out.append(value)
			}
		Append | BorrowAcross => {
			for k in (0.U64).until(n) {
				$out = $out.append(at(k))
			}
			$out = $out.append(fresh_bytes)
		}
		Prepend => {
			$out = $out.append(fresh_bytes)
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
				$out = $out.append(lower(at(k)))
			}
		Sort =>
		# Stable insertion by length into a separate buffer.
			for k in (0.U64).until(n) {
				entry = at(k)
				var $placed = []
				var $done = Bool.False
				for existing in $out {
					if !$done and entry.len() < existing.len() {
						$placed = $placed.append(entry)
						$done = Bool.True
					}
					$placed = $placed.append(existing)
				}
				$out = if ($done) $placed else $placed.append(entry)
			}
		Clear => {}
	}
	$out
}

## Allocations the operation makes on a list that may not be updated in
## place: one list copy, plus a copy of each shared item it rewrites.
copy : Op, U64 -> U64
copy = |op, n|
	match op {
		Update => 2
		Map => 1 + n
		Sort => 2
		_ => 1
	}

own : Op, U64 -> U64
own = |op, n|
	match op {
		Sort => if (n >= 32) 1 else 0
		_ => 0
	}

grows : Op -> Bool
grows = |op|
	match op {
		Append | Prepend | BorrowAcross => Bool.True
		_ => Bool.False
	}

writes : Op -> Bool
writes = |op|
	match op {
		# A copy is within the borrow limitation's ceiling, so a leaked alias
		# would go unseen there; its witnesses use the other writes.
		Set | Append | Update | Map | Prepend => Bool.True
		_ => Bool.False
	}

build : Verdict.Shape, List(U8) -> List(Str)
build = |shape, words| {
	n = words.len()
	match shape {
		Tight => words.fold(List.with_capacity(n), |list, byte| list.append(item(byte)))
		Sliced => words.fold(List.with_capacity(n + 2).append(item(0)), |list, byte| list.append(item(byte))).append(item(1)).sublist({ start: 1, len: n })
		_ => words.fold(List.with_capacity(n + 8), |list, byte| list.append(item(byte)))
	}
}

final! : Op, List(Str), Str, Ctx.Env, U64 => Ctx.Out(List(Str))
final! = |op, list, fresh, env, strays| Ctx.finish!(env, strays, Star.measure!("op", || apply(op, list, fresh, env.knob)))

as_bytes : List(Str) -> List(List(U8))
as_bytes = |list| list.map(|text| text.to_utf8())

run! : Input, List(Ctx.Step) => Verdict.Report
run! = |input, extra| {
	op = ops.get(input.op.to_u64() % ops.len()) ?? Set
	shape = Verdict.shape(input.shape)
	plan = Ctx.tail(input.fixed, input.steps, extra)
	snapshot = input.words.map(item_bytes)
	n = snapshot.len()
	subject = build(shape, input.words)
	alias = if (shape == Shared) subject else []
	fresh = Str.with_capacity(40).concat("z".repeat(30))
	base = Star.live_alloc_count!()
	env = { knob: input.knob, base }
	delivered = Star.measure!(
		"context",
		|| Ctx.route!(input.fixed, plan, subject, env, |list, e, st| final!(op, list, fresh, e, st)),
	)
	after = Star.live_alloc_count!()
	out = delivered.value
	if shape == Shared and Verdict.alias_check(as_bytes(alias), snapshot) != Correct {
		return ChangedAlias
	}
	limit = {
		own: own(op, n),
		copy: copy(op, n),
		# The accepted borrow limitation (see `apply`) may copy once.
		in_place: op != BorrowAcross and (shape == Unique or (shape == Tight and !grows(op))),
		scaffold: Ctx.scaffold_of(input.fixed, plan, input.knob),
	}
	Verdict.judge({
		correct: as_bytes(out.value) == expected(op, snapshot, input.knob),
		limit,
		op: out.op,
		context: delivered.stats,
		strays: out.strays,
		settled: after == base + out.op.exit_live_allocs - out.op.entry_live_allocs,
	})
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.words.len() > 64 or input.steps.len() > 4 {
		return Fuzz.reject
	}
	op = ops.get(input.op.to_u64() % ops.len()) ?? Set
	shape = Verdict.shape(input.shape)
	Verdict.require(run!(input, []))
	Verdict.mark!(input.fixed, Ctx.plan(input.steps), shape)
	Star.mark!(op_name(op))
	snapshot = input.words.map(item_bytes)

	if shape == Unique and snapshot.len() > 0 and writes(op) {
		if run!(input, [Leak]) != Copied {
			crash "an alias kept past the mutation went undetected"
		}
		Star.mark!("mutant:leaked alias")
		if run!(input, [Hold]) != Late {
			crash "a temporary released one statement late went undetected"
		}
		Star.mark!("mutant:late drop")
		# Lowercasing items that are already lowercase changes nothing, and
		# then neither a write through an alias nor a skipped operation shows.
		changed = expected(op, snapshot, input.knob)
		if changed != snapshot {
			if Verdict.alias_check(changed, snapshot) != ChangedAlias {
				crash "a write through a retained alias went undetected"
			}
			Star.mark!("mutant:alias write")
			if Verdict.result_check(snapshot, changed) != Wrong {
				crash "an operation that returned its input unchanged went undetected"
			}
			Star.mark!("mutant:skipped op")
		}
	}
	Fuzz.keep
}

sample : U64 -> List(U8)
sample = |n| List.repeat(0.U8, n).map_with_index(|_, k| ((k * 5 + 1) % 256).to_u8_wrap())

example : Str, List(U8), U8, U8, U8, U64 -> Fuzz.Example(Input)
example = |name, steps, fixed, op, shape, n| Fuzz.example({ name, revision: "1", make: || { steps, fixed, op, shape, knob: n * 3 + 1, words: sample(n) } })

property = Fuzz.target_with!({
	name: "ctxListStr",
	generator: Verdict.input(Fuzz.list(Fuzz.u8, 64), |steps, fixed, op, shape, knob, words| { steps, fixed, op, shape, knob, words }),
	examples: Verdict.examples(ops.len(), example),
	test!,
	show: Str.inspect,
}).with_goals(Verdict.goals.concat(ops.map(op_name)).concat(["mutant:leaked alias", "mutant:late drop", "mutant:alias write", "mutant:skipped op"]))

bench_churn : List(Str) -> List(Str)
bench_churn = |list| {
	n = list.len()
	var $l = list
	for k in (0.U64).until(n) {
		holder = Box.unbox(Box.box({ list: $l, k }))
		$l = holder.list.update(holder.k, |t| t.with_ascii_lowercased()) ?? []
	}
	$l
}

target = Star.suite([
	property,
	Bench.in_place({
		name: "list str churn through contexts",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| List.repeat(0.U8, n).map_with_index(|_, i| item(i.to_u8_wrap())),
		update: bench_churn,
		max_growth: Linear,
	}),
])
