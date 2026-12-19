app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Ctx
import Verdict

## A record of a list and a string reached through composed delivery
## contexts, then rebuilt by record updates and destructuring that rewrite
## its fields with in-place builtins. Each field leaves the dying record by a
## field take (design.md "Field Takes From Dying Aggregates"), so a record
## that arrives uniquely owned is rewritten without copying either field.

Rec : { items : List(U64), label : Str }

Op : [SetItem, AppendItem, Upper, Both, Destructure, Swap]

ops : List(Op)
ops = [SetItem, AppendItem, Upper, Both, Destructure, Swap]

op_name : Op -> Str
op_name = |op|
	match op {
		SetItem => "update set"
		AppendItem => "update append"
		Upper => "update uppercase"
		Both => "update both"
		Destructure => "destructure"
		Swap => "update swap"
	}

Input : { steps : List(U8), fixed : U8, op : U8, shape : U8, knob : U64, items : List(U64) }

apply : Op, Rec, U64 -> Rec
apply = |op, rec, knob| {
	n = rec.items.len()
	i = if (n == 0) 0 else knob % n
	match op {
		SetItem => if (n == 0) rec else { ..rec, items: rec.items.set(i, knob) ?? [] }
		AppendItem => { ..rec, items: rec.items.append(knob) }
		Upper => { ..rec, label: rec.label.with_ascii_uppercased() }
		Both => { items: rec.items.append(knob), label: rec.label.concat("-x") }
		Destructure => {
			{ items, label } = rec
			{ items: items.append(knob), label: label.with_ascii_uppercased() }
		}
		Swap => if (n == 0) rec else { ..rec, items: rec.items.swap(0, i) ?? [] }
	}
}

Model : { items : List(U64), label : List(U8) }

label_bytes : U64 -> List(U8)
label_bytes = |n| List.repeat('r', 24 + n % 9).append('q')

upper : List(U8) -> List(U8)
upper = |bytes| bytes.map(|b| if (b >= 'a' and b <= 'z') b - 32 else b)

expected : Op, Model, U64 -> Model
expected = |op, m, knob| {
	n = m.items.len()
	i = if (n == 0) 0 else knob % n
	at = |k| m.items.get(k) ?? 0
	var $items = []
	for k in (0.U64).until(n) {
		value =
			match op {
				SetItem => if (k == i) knob else at(k)
				Swap => if (k == 0) at(i) else if (k == i) at(0) else at(k)
				_ => at(k)
			}
		$items = $items.append(value)
	}
	match op {
		SetItem | Swap => { items: $items, label: m.label }
		AppendItem => { items: $items.append(knob), label: m.label }
		Upper => { items: $items, label: upper(m.label) }
		Both => { items: $items.append(knob), label: m.label.append('-').append('x') }
		Destructure => { items: $items.append(knob), label: upper(m.label) }
	}
}

## Allocations when the record may not be rewritten in place: one per field
## the operation writes.
copy : Op -> U64
copy = |op|
	match op {
		Both | Destructure => 2
		_ => 1
	}

grows : Op -> Bool
grows = |op|
	match op {
		SetItem | Upper | Swap => Bool.False
		_ => Bool.True
	}

build : Verdict.Shape, List(U64) -> Rec
build = |shape, items| {
	n = items.len()
	text = Str.from_utf8(label_bytes(n)) ?? ""
	match shape {
		Tight => { items: items.fold(List.with_capacity(n), |list, item| list.append(item)), label: Str.with_capacity(text.count_utf8_bytes()).concat(text) }
		Sliced => {
			list = items.fold(List.with_capacity(n + 1).append(0), |acc, item| acc.append(item))
			{ items: list.sublist({ start: 1, len: n }), label: Str.with_capacity(64).concat("#").concat(text).drop_prefix("#") }
		}
		_ => { items: items.fold(List.with_capacity(n + 8), |list, item| list.append(item)), label: Str.with_capacity(64).concat(text) }
	}
}

final! : Op, Rec, Ctx.Env, U64 => Ctx.Out(Rec)
final! = |op, rec, env, strays| Ctx.finish!(env, strays, Star.measure!("op", || apply(op, rec, env.knob)))

as_model : Rec -> Model
as_model = |rec| { items: rec.items, label: rec.label.to_utf8() }

run! : Input, List(Ctx.Step) => Verdict.Report
run! = |input, extra| {
	op = ops.get(input.op.to_u64() % ops.len()) ?? SetItem
	shape = Verdict.shape(input.shape)
	plan = Ctx.tail(input.fixed, input.steps, extra)
	snapshot = { items: input.items.map(|item| item), label: label_bytes(input.items.len()) }
	subject = build(shape, input.items)
	alias = if (shape == Shared) subject else { items: [], label: "" }
	base = Star.live_alloc_count!()
	env = { knob: input.knob, base }
	delivered = Star.measure!(
		"context",
		|| Ctx.route!(input.fixed, plan, subject, env, |rec, e, st| final!(op, rec, e, st)),
	)
	after = Star.live_alloc_count!()
	out = delivered.value
	if shape == Shared and as_model(alias) != snapshot {
		return ChangedAlias
	}
	limit = {
		own: 0,
		copy: copy(op),
		in_place: shape == Unique or (shape == Tight and !grows(op)),
		scaffold: Ctx.scaffold_of(input.fixed, plan, input.knob),
	}
	Verdict.judge({
		correct: as_model(out.value) == expected(op, snapshot, input.knob),
		limit,
		op: out.op,
		context: delivered.stats,
		strays: out.strays,
		settled: after == base + out.op.exit_live_allocs - out.op.entry_live_allocs,
	})
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.items.len() > 200 or input.steps.len() > 4 {
		return Fuzz.reject
	}
	op = ops.get(input.op.to_u64() % ops.len()) ?? SetItem
	shape = Verdict.shape(input.shape)
	Verdict.require(run!(input, []))
	Verdict.mark!(input.fixed, Ctx.plan(input.steps), shape)
	Star.mark!(op_name(op))
	snapshot = { items: input.items, label: label_bytes(input.items.len()) }
	changed = expected(op, snapshot, input.knob)

	if shape == Unique and changed != snapshot {
		if run!(input, [Leak]) != Copied {
			crash "an alias kept past the mutation went undetected"
		}
		Star.mark!("mutant:leaked alias")
		if run!(input, [Hold]) != Late {
			crash "a temporary released one statement late went undetected"
		}
		Star.mark!("mutant:late drop")
		if Verdict.alias_check(changed.items, snapshot.items) != ChangedAlias and Verdict.alias_check(changed.label, snapshot.label) != ChangedAlias {
			crash "a write through a retained alias went undetected"
		}
		Star.mark!("mutant:alias write")
		if Verdict.result_check(snapshot.label, changed.label) == Correct and Verdict.result_check(snapshot.items, changed.items) == Correct {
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

property = Fuzz.target_with!({
	name: "ctxRecord",
	generator: Verdict.input(Fuzz.list(Fuzz.u64, 200), |steps, fixed, op, shape, knob, items| { steps, fixed, op, shape, knob, items }),
	examples: Verdict.examples(ops.len(), example),
	test!,
	show: Str.inspect,
}).with_goals(Verdict.goals.concat(ops.map(op_name)).concat(["mutant:leaked alias", "mutant:late drop", "mutant:alias write", "mutant:skipped op"]))

bench_churn : Rec -> Rec
bench_churn = |rec| {
	n = rec.items.len()
	var $r = rec
	for k in (0.U64).until(n) {
		holder = Box.unbox(Box.box({ rec: $r, k }))
		$r = { ..holder.rec, items: holder.rec.items.set(holder.k, holder.k) ?? [], label: holder.rec.label.with_ascii_uppercased() }
	}
	$r
}

target = Star.suite([
	property,
	Bench.in_place({
		name: "record update churn through contexts",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| build(Unique, sample(n)),
		update: bench_churn,
		max_growth: Linear,
	}),
])
