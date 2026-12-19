app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Ctx
import Verdict

## In-place `Dict(Str, List(Str))` builtins reached through composed delivery
## contexts. Keys are heap strings and values are lists of heap strings, so
## the entries hold nested refcounted data. The key and value an operation
## stores are built before delivery and travel with the final operation.
##
## For a dictionary the `Sliced` shape is a dictionary built by
## `Dict.from_list`, which promises no spare room.

Op : [Overwrite, InsertNew, Remove, Update, Clear]

ops : List(Op)
ops = [Overwrite, InsertNew, Remove, Update, Clear]

op_name : Op -> Str
op_name = |op|
	match op {
		Overwrite => "insert overwrite"
		InsertNew => "insert new"
		Remove => "remove"
		Update => "update"
		Clear => "clear"
	}

Input : { steps : List(U8), fixed : U8, op : U8, shape : U8, knob : U64, count : U8 }

Model : List((List(U8), List(List(U8))))

key_bytes : U64 -> List(U8)
key_bytes = |k| List.repeat('k', 24).concat(k.to_str().to_utf8())

value_bytes : U64 -> List(List(U8))
value_bytes = |k| List.repeat(List.repeat('v', 25 + k % 7), 1 + k % 3)

key : U64 -> Str
key = |k| "kkkkkkkkkkkkkkkkkkkkkkkk${k.to_str()}"

value : U64 -> List(Str)
value = |k| List.repeat("v".repeat(25 + k % 7), 1 + k % 3)

model : U64 -> Model
model = |n| List.repeat(0, n).map_with_index(|_, k| (key_bytes(k), value_bytes(k)))

Stored : { key : Str, value : List(Str) }

## The key the operation names and the value it stores. A new key is one
## past the last.
stored : Op, U64, U64 -> Stored
stored = |op, n, knob| {
	k = if (op == InsertNew or n == 0) n else knob % n
	{ key: key(k), value: value(knob.plus_wrap(1)) }
}

apply : Op, Dict(Str, List(Str)), Stored -> Dict(Str, List(Str))
apply = |op, dict, s|
	match op {
		Overwrite => dict.insert(s.key, s.value)
		InsertNew => dict.insert(s.key, s.value)
		Remove => dict.remove(s.key)
		Update => dict.update(s.key, |found| if (found.is_ok()) Ok(s.value) else Err(Missing))
		Clear => dict.clear()
	}

expected : Op, Model, U64 -> Model
expected = |op, entries, knob| {
	n = entries.len()
	k = if (op == InsertNew or n == 0) n else knob % n
	target_key = key_bytes(k)
	replaced = entries.map(|(kb, vb)| if (kb == target_key) (kb, value_bytes(knob.plus_wrap(1))) else (kb, vb))
	match op {
		Overwrite => if (k < n) replaced else entries.append((target_key, value_bytes(knob.plus_wrap(1))))
		InsertNew => entries.append((target_key, value_bytes(knob.plus_wrap(1))))
		Remove => entries.keep_if(|(kb, _)| kb != target_key)
		Update => replaced
		Clear => []
	}
}

## Whether `dict` holds exactly the model's entries.
matches : Dict(Str, List(Str)), Model -> Bool
matches = |dict, entries| {
	if dict.len() != entries.len() {
		return Bool.False
	}
	for (kb, vb) in entries {
		match dict.get(Str.from_utf8(kb) ?? "") {
			Ok(found) if found.map(|text| text.to_utf8()) == vb => {}
			_ => return Bool.False
		}
	}
	Bool.True
}

## Whether the operation adds an entry: a new key, or any key of an empty
## dictionary.
grows : Op, U64 -> Bool
grows = |op, n| op == InsertNew or (op == Overwrite and n == 0)

build : Verdict.Shape, U64 -> Dict(Str, List(Str))
build = |shape, n| {
	pairs = List.repeat(0, n).map_with_index(|_, k| (key(k), value(k)))
	match shape {
		Tight => pairs.fold(Dict.with_capacity(n), |dict, (k, v)| dict.insert(k, v))
		Sliced => Dict.from_list(pairs)
		_ => pairs.fold(Dict.with_capacity(n + 8), |dict, (k, v)| dict.insert(k, v))
	}
}

final! : Op, Dict(Str, List(Str)), Stored, Ctx.Env, U64 => Ctx.Out(Dict(Str, List(Str)))
final! = |op, dict, s, env, strays| Ctx.finish!(env, strays, Star.measure!("op", || apply(op, dict, s)))

run! : Input, List(Ctx.Step) => [Correct, Wrong, ChangedAlias, Copied, OverBudget, Late, Unsettled]
run! = |input, extra| {
	op = ops.get(input.op.to_u64() % ops.len()) ?? Overwrite
	shape = Verdict.shape(input.shape)
	plan = Ctx.tail(input.fixed, input.steps, extra)
	n = (input.count % 48).to_u64()
	snapshot = model(n)
	subject = build(shape, n)
	alias = if (shape == Shared) subject else Dict.empty()
	s = stored(op, n, input.knob)
	base = Star.live_alloc_count!()
	env = { knob: input.knob, base }
	delivered = Star.measure!(
		"context",
		|| Ctx.route!(input.fixed, plan, subject, env, |dict, e, st| final!(op, dict, s, e, st)),
	)
	after = Star.live_alloc_count!()
	out = delivered.value
	if shape == Shared and !matches(alias, snapshot) {
		return ChangedAlias
	}
	limit = {
		own: 0,
		copy: if (grows(op, n)) 3 else 2,
		in_place: shape == Unique or (shape == Tight and !grows(op, n)),
		scaffold: Ctx.scaffold_of(input.fixed, plan, input.knob),
	}
	Verdict.judge({
		correct: matches(out.value, expected(op, snapshot, input.knob)),
		limit,
		op: out.op,
		context: delivered.stats,
		strays: out.strays,
		settled: after == base + out.op.exit_live_allocs - out.op.entry_live_allocs,
	})
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.steps.len() > 4 {
		return Fuzz.reject
	}
	op = ops.get(input.op.to_u64() % ops.len()) ?? Overwrite
	shape = Verdict.shape(input.shape)
	Verdict.require(run!(input, []))
	Verdict.mark!(input.fixed, Ctx.plan(input.steps), shape)
	Star.mark!(op_name(op))
	n = (input.count % 48).to_u64()

	snapshot = model(n)
	# Clearing a shared dictionary may return an empty one without copying.
	if shape == Unique and op != Clear and expected(op, snapshot, input.knob) != snapshot {
		if run!(input, [Leak]) != Copied {
			crash "an alias kept past the mutation went undetected"
		}
		Star.mark!("mutant:leaked alias")
		if run!(input, [Hold]) != Late {
			crash "a temporary released one statement late went undetected"
		}
		Star.mark!("mutant:late drop")
		changed = apply(op, build(Unique, n), stored(op, n, input.knob))
		if matches(changed, snapshot) {
			crash "the operation left the dictionary unchanged"
		}
		Star.mark!("mutant:alias write")
		if matches(build(Unique, n), expected(op, snapshot, input.knob)) {
			crash "an operation that returned its input unchanged went undetected"
		}
		Star.mark!("mutant:skipped op")
	}
	Fuzz.keep
}

example : Str, List(U8), U8, U8, U8, U64 -> Fuzz.Example(Input)
example = |name, steps, fixed, op, shape, n| Fuzz.example({ name, revision: "1", make: || { steps, fixed, op, shape, knob: n * 3 + 1, count: n.to_u8_wrap() } })

property = Fuzz.target_with!({
	name: "ctxDict",
	generator: Verdict.input(Fuzz.u8, |steps, fixed, op, shape, knob, count| { steps, fixed, op, shape, knob, count }),
	examples: Verdict.examples(ops.len(), example),
	test!,
	show: Str.inspect,
}).with_goals(Verdict.goals.concat(ops.map(op_name)).concat(["mutant:leaked alias", "mutant:late drop", "mutant:alias write", "mutant:skipped op"]))

bench_churn : Dict(Str, List(Str)) -> Dict(Str, List(Str))
bench_churn = |dict| {
	n = dict.len()
	var $d = dict
	for k in (0.U64).until(n) {
		holder = Box.unbox(Box.box({ dict: $d, k }))
		$d = holder.dict.insert(key(holder.k), value(holder.k + 1))
	}
	$d
}

target = Star.suite([
	property,
	Bench.in_place({
		name: "dict overwrites through context",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| build(Unique, n),
		update: bench_churn,
		max_growth: Linear,
	}),
])
