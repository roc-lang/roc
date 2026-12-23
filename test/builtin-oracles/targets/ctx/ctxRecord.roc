app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Ctx
import CtxCross
import Verdict

## A record of a list and a string reached through composed delivery
## contexts, then rebuilt by record updates and destructuring that rewrite
## its fields with in-place builtins. Each field leaves the dying record by a
## field take (design.md "Field Takes From Dying Aggregates"), so a record
## that arrives uniquely owned is rewritten without copying either field.

Rec : { items : List(U64), label : Str }

Op : [SetItem, AppendItem, Upper, Both, Destructure, Swap, OpenAppend, TwoListLoop, DestructureLoop]

ops : List(Op)
ops = [SetItem, AppendItem, Upper, Both, Destructure, Swap, OpenAppend, TwoListLoop, DestructureLoop]

op_name : Op -> Str
op_name = |op|
	match op {
		SetItem => "update set"
		AppendItem => "update append"
		Upper => "update uppercase"
		Both => "update both"
		Destructure => "destructure"
		Swap => "update swap"
		OpenAppend => "open append"
		TwoListLoop => "two list loop"
		DestructureLoop => "destructure loop"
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
		OpenAppend => CtxCross.open_append_item(rec, knob)
		TwoListLoop => {
			aux = List.with_capacity(4).append(1).append(2)
			var $pair = { left: rec.items, right: aux }
			for k in (0.U64).until(2) {
				$pair = CtxCross.step_two_lists($pair, knob.plus_wrap(k))
			}
			{ ..rec, items: $pair.left }
		}
		DestructureLoop => {
			var $cur = rec
			for k in (0.U64).until(3) {
				{ items, label } = $cur
				next_items = if (items.len() == 0) items else items.set(k % items.len(), knob.plus_wrap(k)) ?? []
				next_label = if (k % 2 == 0) label.with_ascii_uppercased() else label.with_ascii_lowercased()
				$cur = { items: next_items, label: next_label }
			}
			$cur
		}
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
		AppendItem | OpenAppend => { items: $items.append(knob), label: m.label }
		Upper => { items: $items, label: upper(m.label) }
		Both => { items: $items.append(knob), label: m.label.append('-').append('x') }
		Destructure => { items: $items.append(knob), label: upper(m.label) }
		TwoListLoop =>
			if n == 0 {
				{ items: [], label: m.label }
			} else {
				k0 = knob
				k1 = knob.plus_wrap(1)
				i0 = k0 % n
				i1 = k1 % n
				var $res = []
				for idx in (0.U64).until(n) {
					val = if (idx == i1) k1 else if (idx == i0) k0 else at(idx)
					$res = $res.append(val)
				}
				{ items: $res, label: m.label }
			}
		DestructureLoop =>
			if n == 0 {
				{ items: [], label: upper(m.label) }
			} else {
				k0 = knob
				k1 = knob.plus_wrap(1)
				k2 = knob.plus_wrap(2)
				i0 = 0.U64 % n
				i1 = 1.U64 % n
				i2 = 2.U64 % n
				var $res = []
				for idx in (0.U64).until(n) {
					val = if (idx == i2) k2 else if (idx == i1) k1 else if (idx == i0) k0 else at(idx)
					$res = $res.append(val)
				}
				{ items: $res, label: upper(m.label) }
			}
	}
}

own : Op -> U64
own = |op|
	match op {
		TwoListLoop => 1
		_ => 0
	}

## Allocations when the record may not be rewritten in place: one per field
## the operation writes.
copy : Op -> U64
copy = |op|
	match op {
		Both | Destructure | DestructureLoop => 2
		_ => 1
	}

grows : Op -> Bool
grows = |op|
	match op {
		SetItem | Upper | Swap | TwoListLoop | DestructureLoop => Bool.False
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

clamp_knob : U64 -> U64
clamp_knob = |k| if (k >= U64.highest - 1) k % (U64.highest - 1) else k

run! : Input, List(Ctx.Step) => Verdict.Report
run! = |input, extra| {
	op = ops.get(input.op.to_u64() % ops.len()) ?? SetItem
	shape = Verdict.shape(input.shape)
	knob = clamp_knob(input.knob)
	plan = Ctx.tail(input.fixed, input.steps, extra)
	snapshot = { items: input.items.map(|item| item), label: label_bytes(input.items.len()) }
	subject = build(shape, input.items)
	alias = if (shape == Shared) subject else { items: [], label: "" }
	base = Star.live_alloc_count!()
	env = { knob, base }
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
		own: own(op),
		copy: copy(op),
		in_place: shape == Unique or (shape == Tight and !grows(op)),
		scaffold: Ctx.scaffold_of(input.fixed, plan, knob),
	}
	Verdict.judge_case({
		correct: as_model(out.value) == expected(op, snapshot, knob),
		limit,
		op: out.op,
		context: delivered.stats,
		strays: out.strays,
		settled: Verdict.is_settled(base, after, out.op),
	})
}

method_aliases_ok : Bool -> Bool
method_aliases_ok = |ok| ok

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.items.len() > 200 or input.steps.len() > 4 {
		return Fuzz.reject
	}
	op = ops.get(input.op.to_u64() % ops.len()) ?? SetItem
	shape = Verdict.shape(input.shape)
	knob = clamp_knob(input.knob)
	Verdict.require(run!(input, []))
	aliases_ok = CtxCross.check_method_aliases(knob)
	if !method_aliases_ok(aliases_ok) {
		crash "cross-module method alias check failed"
	}
	if method_aliases_ok(!aliases_ok) {
		crash "mutant:method aliases went undetected"
	}
	Verdict.mark!(input.fixed, Ctx.plan(input.steps), shape)
	Star.mark!(op_name(op))
	Star.mark!("method aliases")
	Star.mark!("mutant:method aliases")
	snapshot = { items: input.items, label: label_bytes(input.items.len()) }
	changed = expected(op, snapshot, knob)

	if shape == Unique and changed != snapshot {
		if run!(input, [Leak]) != Copied {
			crash "an alias kept past the mutation went undetected"
		}
		Star.mark!("mutant:leaked alias")
		Verdict.check_late!(|{}| run!(input, [Hold]))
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
}).with_goals(Verdict.goals.concat(ops.map(op_name)).concat(["method aliases", "mutant:method aliases"]).concat(Verdict.mutant_goals))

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
