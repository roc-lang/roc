app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Ctx
import Verdict

## In-place `Set(Str)` builtins reached through composed delivery contexts.
## Items are heap strings. The item an operation names is built before
## delivery and travels with the final operation. For a set the `Sliced`
## shape is a set built by `Set.from_list`, which promises no spare room.

Op : [InsertExisting, InsertNew, Remove, Clear]

ops : List(Op)
ops = [InsertExisting, InsertNew, Remove, Clear]

op_name : Op -> Str
op_name = |op|
	match op {
		InsertExisting => "insert existing"
		InsertNew => "insert new"
		Remove => "remove"
		Clear => "clear"
	}

Input : { steps : List(U8), fixed : U8, op : U8, shape : U8, knob : U64, count : U8 }

item_bytes : U64 -> List(U8)
item_bytes = |k| List.repeat('s', 24).concat(k.to_str().to_utf8())

item : U64 -> Str
item = |k| "ssssssssssssssssssssssss${k.to_str()}"

## The item the operation names: an existing one, or one past the last.
named : Op, U64, U64 -> U64
named = |op, n, knob| if (op == InsertNew or n == 0) n else knob % n

apply : Op, Set(Str), Str -> Set(Str)
apply = |op, set, text|
	match op {
		InsertExisting | InsertNew => set.insert(text)
		Remove => set.remove(text)
		Clear => set.clear()
	}

## The expected members as byte lists, in no particular order.
expected : Op, U64, U64 -> List(List(U8))
expected = |op, n, knob| {
	k = named(op, n, knob)
	members = original(n)
	match op {
		InsertExisting | InsertNew => if (k < n) members else members.append(item_bytes(k))
		Remove => members.keep_if(|bytes| bytes != item_bytes(k))
		Clear => []
	}
}

original : U64 -> List(List(U8))
original = |n| List.repeat(0, n).map_with_index(|_, k| item_bytes(k))

matches : Set(Str), List(List(U8)) -> Bool
matches = |set, members| set.len() == members.len() and members.all(|bytes| set.contains(Str.from_utf8(bytes) ?? ""))

build : Verdict.Shape, U64 -> Set(Str)
build = |shape, n| {
	items = List.repeat(0, n).map_with_index(|_, k| item(k))
	match shape {
		Tight => items.fold(Set.with_capacity(n), |set, text| set.insert(text))
		Sliced => Set.from_list(items)
		_ => items.fold(Set.with_capacity(n + 8), |set, text| set.insert(text))
	}
}

final! : Op, Set(Str), Str, Ctx.Env, U64 => Ctx.Out(Set(Str))
final! = |op, set, text, env, strays| Ctx.finish!(env, strays, Star.measure!("op", || apply(op, set, text)))

run! : Input, List(Ctx.Step) => [Correct, Wrong, ChangedAlias, Copied, OverBudget, Late, Unsettled]
run! = |input, extra| {
	op = ops.get(input.op.to_u64() % ops.len()) ?? InsertExisting
	shape = Verdict.shape(input.shape)
	plan = Ctx.tail(input.fixed, input.steps, extra)
	n = (input.count % 48).to_u64()
	snapshot = original(n)
	subject = build(shape, n)
	alias = if (shape == Shared) subject else Set.empty()
	text = item(named(op, n, input.knob))
	base = Star.live_alloc_count!()
	env = { knob: input.knob, base }
	delivered = Star.measure!(
		"context",
		|| Ctx.route!(input.fixed, plan, subject, env, |set, e, st| final!(op, set, text, e, st)),
	)
	after = Star.live_alloc_count!()
	out = delivered.value
	if shape == Shared and !matches(alias, snapshot) {
		return ChangedAlias
	}
	# Inserting into an empty set always adds an item.
	grows = op == InsertNew or (op == InsertExisting and n == 0)
	limit = {
		own: 0,
		copy: if (grows) 3 else 2,
		in_place: shape == Unique or (shape == Tight and !grows),
		scaffold: Ctx.scaffold_of(input.fixed, plan, input.knob),
	}
	Verdict.judge({
		correct: matches(out.value, expected(op, n, input.knob)),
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
	op = ops.get(input.op.to_u64() % ops.len()) ?? InsertExisting
	shape = Verdict.shape(input.shape)
	Verdict.require(run!(input, []))
	Verdict.mark!(input.fixed, Ctx.plan(input.steps), shape)
	Star.mark!(op_name(op))
	n = (input.count % 48).to_u64()

	# Inserting an existing item leaves the set unchanged, so a leaked alias
	# costs no copy there; the witnesses use operations that write.
	if shape == Unique and n > 0 and (op == InsertNew or op == Remove) {
		if run!(input, [Leak]) != Copied {
			crash "an alias kept past the mutation went undetected"
		}
		Star.mark!("mutant:leaked alias")
		if run!(input, [Hold]) != Late {
			crash "a temporary released one statement late went undetected"
		}
		Star.mark!("mutant:late drop")
		changed = apply(op, build(Unique, n), item(named(op, n, input.knob)))
		if matches(changed, original(n)) {
			crash "a write through a retained alias went undetected"
		}
		Star.mark!("mutant:alias write")
		if matches(build(Unique, n), expected(op, n, input.knob)) {
			crash "an operation that returned its input unchanged went undetected"
		}
		Star.mark!("mutant:skipped op")
	}
	Fuzz.keep
}

example : Str, List(U8), U8, U8, U8, U64 -> Fuzz.Example(Input)
example = |name, steps, fixed, op, shape, n| Fuzz.example({ name, revision: "1", make: || { steps, fixed, op, shape, knob: n * 3 + 1, count: n.to_u8_wrap() } })

property = Fuzz.target_with!({
	name: "ctxSet",
	generator: Verdict.input(Fuzz.u8, |steps, fixed, op, shape, knob, count| { steps, fixed, op, shape, knob, count }),
	examples: Verdict.examples(ops.len(), example),
	test!,
	show: Str.inspect,
}).with_goals(Verdict.goals.concat(ops.map(op_name)).concat(["mutant:leaked alias", "mutant:late drop", "mutant:alias write", "mutant:skipped op"]))

bench_churn : Set(Str) -> Set(Str)
bench_churn = |set| {
	n = set.len()
	var $s = set
	for k in (0.U64).until(n) {
		holder = Box.unbox(Box.box({ set: $s, k }))
		$s = holder.set.remove(item(holder.k)).insert(item(holder.k + n))
	}
	$s
}

target = Star.suite([
	property,
	Bench.in_place({
		name: "set churn through contexts",
		cases: [128.U64, 256, 512, 1024, 2048, 4096],
		setup: |n| build(Unique, n),
		update: bench_churn,
		max_growth: Linear,
	}),
])
