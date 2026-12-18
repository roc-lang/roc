app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import Ctx
import Verdict

## In-place `Str` builtins reached through composed delivery contexts. The
## reference works on UTF-8 byte lists built from the same pieces, never on
## the string operations under test.

Op : [Concat, Upper, Lower, Trim, TrimStart, TrimEnd, ReserveConcat, DropPrefix, DropSuffix, DropLastBytes]

ops : List(Op)
ops = [Concat, Upper, Lower, Trim, TrimStart, TrimEnd, ReserveConcat, DropPrefix, DropSuffix, DropLastBytes]

op_name : Op -> Str
op_name = |op|
	match op {
		Concat => "concat"
		Upper => "with_ascii_uppercased"
		Lower => "with_ascii_lowercased"
		Trim => "trim"
		TrimStart => "trim_start"
		TrimEnd => "trim_end"
		ReserveConcat => "reserve concat"
		DropPrefix => "drop_prefix"
		DropSuffix => "drop_suffix"
		DropLastBytes => "drop_last_bytes"
	}

Input : { steps : List(U8), fixed : U8, op : U8, shape : U8, knob : U64, pieces : List(U8) }

## Pieces of text: ASCII letters of both cases, digits, two whitespace
## characters and multi-byte scalars.
pieces : List(Str)
pieces = ["a", "Z", "q", "M", "9", " ", "\t", "é", "世", "🦆", "x", "-"]

piece : U8 -> Str
piece = |byte| pieces.get(byte.to_u64() % pieces.len()) ?? "a"

## The same text as bytes, assembled independently of `Str.concat`.
model : List(U8) -> List(U8)
model = |indices| indices.fold([], |bytes, byte| bytes.concat(piece(byte).to_utf8()))

suffix : Str
suffix = "-x"

apply : Op, Str, U64 -> Str
apply = |op, text, knob|
	match op {
		Concat => text.concat(suffix)
		Upper => text.with_ascii_uppercased()
		Lower => text.with_ascii_lowercased()
		Trim => text.trim()
		TrimStart => text.trim_start()
		TrimEnd => text.trim_end()
		ReserveConcat => text.reserve(2).concat(suffix)
		DropPrefix => text.drop_prefix("a")
		DropSuffix => text.drop_suffix("-")
		DropLastBytes => text.drop_last_bytes(knob % 3) ?? text
	}

is_space : U8 -> Bool
is_space = |byte| byte == ' ' or byte == '\t'

is_continuation : U8 -> Bool
is_continuation = |byte| byte >= 128 and byte < 192

expected : Op, List(U8), U64 -> List(U8)
expected = |op, bytes, knob| {
	n = bytes.len()
	at = |k| bytes.get(k) ?? 0
	first_kept = {
		var $k = 0
		while $k < n and is_space(at($k)) {
			$k = $k + 1
		}
		$k
	}
	end_kept = {
		var $k = n
		while $k > first_kept and is_space(at($k - 1)) {
			$k = $k - 1
		}
		$k
	}
	range : U64, U64 -> List(U8)
	range = |start, end| {
		var $out = []
		for k in start.until(end) {
			$out = $out.append(at(k))
		}
		$out
	}
	match op {
		Concat | ReserveConcat => range(0, n).append('-').append('x')
		Upper => range(0, n).map(|b| if (b >= 'a' and b <= 'z') b - 32 else b)
		Lower => range(0, n).map(|b| if (b >= 'A' and b <= 'Z') b + 32 else b)
		Trim => range(first_kept, end_kept)
		TrimStart => range(first_kept, n)
		TrimEnd => {
			var $k = n
			while $k > 0 and is_space(at($k - 1)) {
				$k = $k - 1
			}
			range(0, $k)
		}
		DropPrefix => if (n > 0 and at(0) == 'a') range(1, n) else range(0, n)
		DropSuffix => if (n > 0 and at(n - 1) == '-') range(0, n - 1) else range(0, n)
		DropLastBytes => {
			count = knob % 3
			if count >= n {
				[]
			} else if is_continuation(at(n - count)) {
				range(0, n)
			} else {
				range(0, n - count)
			}
		}
	}
}

## Whether the operation produces new bytes, so a shared string must be
## copied when it is on the heap.
writes : Op -> Bool
writes = |op|
	match op {
		Concat | ReserveConcat | Upper | Lower => Bool.True
		_ => Bool.False
	}

## Whether the operation adds bytes and may grow a string without room.
grows : Op -> Bool
grows = |op|
	match op {
		Concat | ReserveConcat => Bool.True
		_ => Bool.False
	}

build : Verdict.Shape, List(U8) -> Str
build = |shape, indices| {
	n = model(indices).len()
	match shape {
		Tight => indices.fold(Str.with_capacity(n), |text, byte| text.concat(piece(byte)))
		Sliced => indices.fold(Str.with_capacity(n + 1).concat("#"), |text, byte| text.concat(piece(byte))).drop_prefix("#")
		_ => indices.fold(Str.with_capacity(n + 32), |text, byte| text.concat(piece(byte)))
	}
}

final! : Op, Str, Ctx.Env, U64 => Ctx.Out(Str)
final! = |op, text, env, strays| Ctx.finish!(env, strays, Star.measure!("op", || apply(op, text, env.knob)))

run! : Input, List(Ctx.Step) => Verdict.Report
run! = |input, extra| {
	op = ops.get(input.op.to_u64() % ops.len()) ?? Concat
	shape = Verdict.shape(input.shape)
	plan = Ctx.tail(input.fixed, input.steps, extra)
	snapshot = model(input.pieces)
	subject = build(shape, input.pieces)
	{ delivered, after, base, alias_changed } = if shape == Shared {
		alias = subject
		start = Star.live_alloc_count!()
		env = { knob: input.knob, base: start }
		d = Star.measure!(
			"context",
			|| Ctx.route!(input.fixed, plan, subject, env, |text, e, st| final!(op, text, e, st)),
		)
		end = Star.live_alloc_count!()
		changed = Verdict.alias_check(alias.to_utf8(), snapshot) != Correct
		{ delivered: d, after: end, base: start, alias_changed: changed }
	} else {
		start = Star.live_alloc_count!()
		env = { knob: input.knob, base: start }
		d = Star.measure!(
			"context",
			|| Ctx.route!(input.fixed, plan, subject, env, |text, e, st| final!(op, text, e, st)),
		)
		end = Star.live_alloc_count!()
		{ delivered: d, after: end, base: start, alias_changed: False }
	}
	out = delivered.value
	if alias_changed {
		return ChangedAlias
	}
	limit = {
		own: 0,
		copy: 1,
		in_place: shape == Unique or (shape == Tight and !grows(op)),
		scaffold: Ctx.scaffold_of(input.fixed, plan, input.knob),
	}
	Verdict.judge({
		correct: out.value.to_utf8() == expected(op, snapshot, input.knob),
		limit,
		op: out.op,
		context: delivered.stats,
		strays: out.strays,
		settled: after == base + out.op.exit_live_allocs - out.op.entry_live_allocs,
	})
}

test! : Input => Fuzz.Outcome
test! = |input| {
	if input.pieces.len() > 200 or input.steps.len() > 4 {
		return Fuzz.reject
	}
	op = ops.get(input.op.to_u64() % ops.len()) ?? Concat
	shape = Verdict.shape(input.shape)
	Verdict.require(run!(input, []))
	Verdict.mark!(input.fixed, Ctx.plan(input.steps), shape)
	Star.mark!(op_name(op))
	bytes = model(input.pieces)
	if bytes.len() >= 24 {
		Star.mark!("heap")
	} else {
		Star.mark!("small")
	}

	# Mutant witnesses on a unique heap string with room that the operation
	# rewrites.
	if shape == Unique and bytes.len() >= 24 and writes(op) {
		if run!(input, [Leak]) != Copied {
			crash "an alias kept past the mutation went undetected"
		}
		Star.mark!("mutant:leaked alias")
		if run!(input, [Hold]) != Late {
			crash "a temporary released one statement late went undetected"
		}
		Star.mark!("mutant:late drop")
		changed = expected(op, bytes, input.knob)
		if changed != bytes {
			if Verdict.alias_check(changed, bytes) != ChangedAlias {
				crash "a write through a retained alias went undetected"
			}
			Star.mark!("mutant:alias write")
			if Verdict.result_check(bytes, changed) != Wrong {
				crash "an operation that returned its input unchanged went undetected"
			}
			Star.mark!("mutant:skipped op")
		}
	}
	Fuzz.keep
}

sample : U64 -> List(U8)
sample = |n| List.repeat(0.U8, n).map_with_index(|_, k| ((k * 7 + 3) % 256).to_u8_wrap())

example : Str, List(U8), U8, U8, U8, U64 -> Fuzz.Example(Input)
example = |name, steps, fixed, op, shape, n| Fuzz.example({ name, revision: "1", make: || { steps, fixed, op, shape, knob: n * 3 + 1, pieces: sample(n) } })

## Text that every slicing operation shortens: whitespace on both sides for
## the trims, a leading `a` and a trailing `-` for the prefix and suffix
## drops, in unique and shared storage.
edges : List(Fuzz.Example(Input))
edges = {
	middle = [1.U8, 2, 7, 8, 9, 3, 1, 2, 7, 8, 9, 3, 1, 2, 7, 8, 9, 3, 1, 2, 7, 8, 9, 3]
	spaced = [5, 6, 5].concat(middle).concat([6, 5])
	marked = [0].concat(middle).concat([11])
	[(3, spaced), (4, spaced), (5, spaced), (7, marked), (8, marked), (9, marked)].join_map(|(op, text)|
		[0.U8, 2].map(|shape| Fuzz.example({ name: "edge op ${op.to_str()} shape ${shape.to_str()}", revision: "1", make: || { steps: [op, 24], fixed: 0, op, shape, knob: 1, pieces: text } })))
}

## Uppercase a string n times through a box and a dying record: in place
## this is linear, a copy per step would be quadratic.
churn : U64 -> U64
churn = |n| {
	var $text = "a".repeat(n)
	for k in (0.U64).until(n) {
		holder = Box.unbox(Box.box({ text: $text, at: k }))
		$text = if (holder.at % 2 == 0) holder.text.with_ascii_uppercased() else holder.text.with_ascii_lowercased()
	}
	$text.count_utf8_bytes()
}

target = Star.suite([
	Fuzz.target_with!({
		name: "ctxStr",
		generator: Verdict.input(Fuzz.list(Fuzz.u8, 200), |steps, fixed, op, shape, knob, indices| { steps, fixed, op, shape, knob, pieces: indices }),
		examples: Verdict.examples(ops.len(), example).concat(edges),
		test!,
		show: Str.inspect,
	}).with_goals(Verdict.goals.concat(ops.map(op_name)).concat(["heap", "small", "mutant:leaked alias", "mutant:late drop", "mutant:alias write", "mutant:skipped op"])),
	Bench.workload({ name: "case churn through contexts", cases: [256, 512, 1024, 2048, 4096, 8192], setup: |n| n, run: churn, max_growth: Linear }),
])
