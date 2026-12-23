import pf.Fuzz
import pf.Star

## Independent reference for lazy `Iter` and `Stream` pipelines. Items carry a
## numeric code inside a heap payload. The reference applies every stage to a
## plain `List(U64)` of codes with loops written here, never with the Iter or
## Stream builtin under test, and predicts which stages keep an exact length.
IterModel :: {}.{

	## One adapter of a pipeline. Parameters choose the predicate, the
	## transform or the count, so the same stage kind is exercised with
	## different selectivities.
	Stage : [
		Map(U8),
		Index,
		Keep(U8),
		Drop(U8),
		KeepOks(U8),
		KeepErrs(U8),
		Take(U8),
		DropFirst(U8),
		StepBy(U8),
		Prepend(U8),
		Append(U8),
		Concat(List(U8), Bool),
		JoinMap(U8, Bool),
		Lift,
	]

	## Where the items come from. `Listed` owns its list uniquely, `Shared`
	## keeps the list alive in the caller, `Sliced` iterates a seamless slice
	## with a nonzero offset, `Spare` a list with unused capacity, and `Exact`
	## and `Unknown` are custom sources with an exact or unknown length.
	Source : [Listed, Shared, Sliced, Spare, Exact, Unknown, Single(U8), Empty]

	Case : { codes : List(U8), source : Source, stages : List(Stage), stop : U8, nested : Bool }

	## How to build a refcounted item from a code and read the code back.
	## `code` crashes when the payload no longer matches its code.
	Shape(a) : { make : U64 -> a, code : a -> U64, word : U64, a -> Word, name : Str }

	Word := { code : U64, text : Str }.{
		plus : Word, Word -> Word
		plus = |a, b| Word.{ code: a.code + b.code, text: "(${a.text}+${b.text})" }

		times : Word, Word -> Word
		times = |a, b| Word.{ code: a.code, text: "(${a.text}*${b.text})" }

		default : () -> Word
		default = || Word.{ code: 0, text: "default" }

		min : Word, Word -> Word
		min = |a, b| if (b.code < a.code) b else a

		max : Word, Word -> Word
		max = |a, b| if (b.code > a.code) b else a
	}

	word_code : Word -> U64
	word_code = |w| w.code

	word_text : Word -> Str
	word_text = |w| w.text

	## Item payloads are padded past the 23-byte small-string limit, so every
	## item is a real heap allocation.
	text : U64 -> Str
	text = |c| "${c.to_str()}:iter oracle heap payload"

	## Runtime strings straddling the 23/24-byte inline/heap boundary (`len == 23`
	## vs `len == 24`) plus a seamless-sliced string whose parent stays alive.
	boundary_str : U64, U64 -> Str
	boundary_str = |seed, target_len| {
		ch = Str.from_utf8([('a' + (seed % 26).to_u8_wrap())]) ?? "a"
		Str.with_capacity(target_len).concat(ch.repeat(target_len))
	}

	sliced_capture : U64 -> { owner : Str, slice : Str, expected : Str }
	sliced_capture = |seed| {
		tag = boundary_str(seed, 24)
		owner = "<parent-prefix:${tag}:parent-suffix>"
		rest = owner.drop_first_bytes(15) ?? crash "slice prefix"
		slice = rest.drop_last_bytes(15) ?? crash "slice suffix"
		if slice != tag {
			crash "sliced_capture mismatch"
		}
		{ owner, slice, expected: tag }
	}

	parse : Str -> U64
	parse = |s| {
		var $n = 0.U64
		for byte in s.to_utf8() {
			if byte == ':' {
				break
			}
			if byte < '0' or byte > '9' {
				crash "an item payload lost its code"
			}
			$n = $n * 10 + (byte - '0').to_u64()
		}
		if s != text($n) {
			crash "an item payload was corrupted"
		}
		$n
	}

	str_shape : Shape(Str)
	str_shape = { make: text, code: parse, word: |i, s| Word.{ code: parse(s), text: "${i.to_str()}:${s}" }, name: "str" }

	nested_make : U64 -> List(Str)
	nested_make = |c| [text(c), "nested:${c.to_str()}:second heap element"]

	nested_code : List(Str) -> U64
	nested_code = |xs| match xs.first() {
		Ok(head) => {
			c = parse(head)
			if xs != nested_make(c) {
				crash "a nested item was corrupted"
			}
			c
		}
		Err(_) => crash "a nested item lost its elements"
	}

	nested_shape : Shape(List(Str))
	nested_shape = {
		make: nested_make,
		code: nested_code,
		word: |i, xs| Word.{ code: nested_code(xs), text: "${i.to_str()}:${xs.first() ?? crash "empty nested item"}" },
		name: "nested",
	}

	# --- Stage semantics on codes, shared by the pipeline and the reference ---

	modulus : U64
	modulus = 1000003

	mapped : U64, U8 -> U64
	mapped = |c, k| (c * 31 + k.to_u64()) % modulus

	indexed : U64, U64 -> U64
	indexed = |i, c| (c * 7 + i) % modulus

	selected : U64, U8 -> Bool
	selected = |c, t| c % 3 != t.to_u64() % 3

	## `KeepOks`/`KeepErrs` transform. Both sides carry a different refcounted
	## payload, so the discarded side must be released.
	sorted : U64, U8 -> Try(U64, U64)
	sorted = |c, t| if (c % 2 == t.to_u64() % 2) Ok((c + 1) % modulus) else Err((c + 2) % modulus)

	## The zero to two codes `JoinMap` replaces a code with.
	joined : U64, U8 -> List(U64)
	joined = |c, t| {
		first = (c * 13 + 1) % modulus
		second = (c * 13 + 2) % modulus
		match (c + t.to_u64()) % 3 {
			0 => []
			1 => [first]
			_ => [first, second]
		}
	}

	# --- Reference ---

	source_codes : Case -> List(U64)
	source_codes = |case| match case.source {
		Single(c) => [c.to_u64()]
		Empty => []
		_ => case.codes.map(|c| c.to_u64())
	}

	keep_list : List(U64), (U64 -> Bool) -> List(U64)
	keep_list = |xs, keep| {
		var $out = []
		for x in xs {
			if keep(x) {
				$out = $out.append(x)
			}
		}
		$out
	}

	stage_ref : List(U64), Stage -> List(U64)
	stage_ref = |xs, stage| match stage {
		Map(k) => xs.map(|c| mapped(c, k))
		Index => {
			var $out = []
			var $i = 0
			for x in xs {
				$out = $out.append(indexed($i, x))
				$i = $i + 1
			}
			$out
		}
		Keep(t) => keep_list(xs, |c| selected(c, t))
		Drop(t) => keep_list(xs, |c| !selected(c, t))
		KeepOks(t) => {
			var $out = []
			for x in xs {
				match sorted(x, t) {
					Ok(v) => {
						$out = $out.append(v)
					}
					Err(_) => {}
				}
			}
			$out
		}
		KeepErrs(t) => {
			var $out = []
			for x in xs {
				match sorted(x, t) {
					Err(v) => {
						$out = $out.append(v)
					}
					Ok(_) => {}
				}
			}
			$out
		}
		Take(n) => {
			var $out = []
			for x in xs {
				if $out.len() < n.to_u64() {
					$out = $out.append(x)
				}
			}
			$out
		}
		DropFirst(n) => {
			var $out = []
			var $i = 0
			for x in xs {
				if $i >= n.to_u64() {
					$out = $out.append(x)
				}
				$i = $i + 1
			}
			$out
		}
		StepBy(s) => {
			var $out = []
			var $i = 0
			for x in xs {
				if s > 0 and $i % s.to_u64() == 0 {
					$out = $out.append(x)
				}
				$i = $i + 1
			}
			$out
		}
		Prepend(c) => [c.to_u64()].concat(xs)
		Append(c) => xs.concat([c.to_u64()])
		Concat(more, _) => xs.concat(more.map(|c| c.to_u64()))
		JoinMap(t, _) => {
			var $out = []
			for x in xs {
				for y in joined(x, t) {
					$out = $out.append(y)
				}
			}
			$out
		}
		Lift => xs
	}

	## The codes after each stage: element 0 is the source, the last element
	## is the pipeline's output.
	layers : Case -> List(List(U64))
	layers = |case| case.stages.fold([source_codes(case)], |acc, stage| acc.append(stage_ref(acc.last() ?? [], stage)))

	expected : Case -> List(U64)
	expected = |case| layers(case).last() ?? []

	## Whether the pipeline promises an exact length up front, computed from
	## the stage kinds and `JoinMap`'s input. A count-changing filter loses the
	## length; a zero count or zero stride makes it exactly zero again.
	## `JoinMap` knows its length only when its input is known to be empty.
	known : Case -> Bool
	known = |case| {
		start = match case.source {
			Unknown => Bool.False
			_ => Bool.True
		}
		inputs = layers(case)
		var $known = start
		var $i = 0
		for stage in case.stages {
			input = inputs.get($i) ?? crash "layer"
			$known = match stage {
				Keep(_) | Drop(_) | KeepOks(_) | KeepErrs(_) => Bool.False
				Take(n) => $known or n == 0
				StepBy(s) => $known or s == 0
				Concat(_, unknown) => $known and !unknown
				JoinMap(_, _) => $known and input.is_empty()
				_ => $known
			}
			$i = $i + 1
		}
		$known
	}

	expected_hint : Case -> Try(U64, [Unknown])
	expected_hint = |case| if (known(case)) Ok(expected(case).len()) else Err(Unknown)

	# --- Demand: how far a lazy pipeline pulls each stage's input ---

	Demand : [All, Count(U64)]

	## Number of input items consumed before the `d`-th output was produced,
	## given each output's input position.
	producing : List(U64), U64 -> U64
	producing = |positions, d| if (d == 0) 0 else (positions.get(d - 1) ?? crash "demand beyond output") + 1

	## Input positions that produced each output of a stage, for the filter
	## and stride stages whose outputs are a subsequence of their inputs.
	origins : List(U64), Stage -> List(U64)
	origins = |xs, stage| {
		var $out = []
		var $i = 0
		for x in xs {
			keep = match stage {
				Keep(t) => selected(x, t)
				Drop(t) => !selected(x, t)
				KeepOks(t) | KeepErrs(t) => {
					is_ok = match sorted(x, t) {
						Ok(_) => Bool.True
						Err(_) => Bool.False
					}
					match stage {
						KeepOks(_) => is_ok
						_ => !is_ok
					}
				}
				StepBy(s) => s > 0 and $i % s.to_u64() == 0
				_ => Bool.True
			}
			if keep {
				$out = $out.append($i)
			}
			$i = $i + 1
		}
		$out
	}

	## Input positions that produced each output of a `JoinMap` stage.
	join_origins : List(U64), U8 -> List(U64)
	join_origins = |xs, t| {
		var $out = []
		var $i = 0
		for x in xs {
			for _ in joined(x, t) {
				$out = $out.append($i)
			}
			$i = $i + 1
		}
		$out
	}

	## Translate a demand on a stage's output into a demand on its input.
	## `Count(d)` pulls exactly d items and never asks for the end; `All`
	## pulls every item and then the terminating `Done`.
	input_demand : List(U64), Stage, Demand -> Demand
	input_demand = |input, stage, out_demand| {
		n = input.len()
		match stage {
			Take(k) => {
				limit = k.to_u64()
				wanted = match out_demand {
					All => limit
					Count(d) => U64.min(d, limit)
				}
				# Once take_first has yielded its last item it stops pulling.
				if wanted < limit or limit <= n {
					Count(U64.min(wanted, n))
				} else {
					All
				}
			}
			StepBy(0) => Count(0)
			_ => match out_demand {
				All => All
				# Nothing asked of this stage, so it never pulls its input.
				Count(0) => Count(0)
				Count(d) => match stage {
					Map(_) | Index | Lift => Count(d)
					Prepend(_) => Count(d - U64.min(d, 1))
					Append(_) | Concat(_, _) => if (d <= n) Count(d) else All
					DropFirst(k) => Count(d + k.to_u64())
					JoinMap(t, _) => Count(producing(join_origins(input, t), d))
					_ => Count(producing(origins(input, stage), d))
				}
			}
		}
	}

	## The demand on every layer, from the consumer's demand on the output.
	## Element i is the demand on layer i (0 is the source).
	demands : Case, Demand -> List(Demand)
	demands = |case, consumer| {
		ls = layers(case)
		var $demand = consumer
		var $out = [consumer]
		var $i = case.stages.len()
		while $i > 0 {
			stage = case.stages.get($i - 1) ?? crash "stage"
			input = ls.get($i - 1) ?? crash "layer"
			$demand = input_demand(input, stage, $demand)
			$out = $out.prepend($demand)
			$i = $i - 1
		}
		$out
	}

	## Callback calls a stage makes under a demand on its input, and the
	## advance calls a custom source makes (one more for the final `NoMore`).
	calls : Demand, U64 -> U64
	calls = |demand, len| match demand {
		All => len
		Count(d) => d
	}

	advances : Demand, U64 -> U64
	advances = |demand, len| match demand {
		All => len + 1
		Count(d) => d
	}

	# --- Verdicts shared by both targets ---

	Verdict : [Correct, WrongItems, WrongHint, StaleHint, Regrown, OverBudget, Retained, Released]

	judge_items : List(U64), List(U64) -> Verdict
	judge_items = |wanted, got| if (wanted == got) Correct else WrongItems

	judge_hint : Try(U64, [Unknown]), Try(U64, [Unknown]) -> Verdict
	judge_hint = |wanted, got| if (wanted == got) Correct else WrongHint

	## A hint seen during a walk must be unknown or the exact number of items
	## still to come. A pipeline that knew its length up front keeps knowing it.
	judge_walk_hint : Bool, U64, Try(U64, [Unknown]) -> Verdict
	judge_walk_hint = |initially_known, remaining, got| match got {
		Ok(k) if k == remaining => Correct
		Ok(_) => WrongHint
		Err(Unknown) => if (initially_known) StaleHint else Correct
	}

	## An exact length lets collection reserve once, so the result never grows.
	judge_regrowth : Try(U64, [Unknown]), U64 -> Verdict
	judge_regrowth = |hint, reallocs| match hint {
		Ok(_) if reallocs > 0 => Regrown
		_ => Correct
	}

	## Live allocations after the consumer's result is dropped must equal the
	## count before it ran: more is a leak, fewer is an extra release.
	judge_balance : U64, U64 -> Verdict
	judge_balance = |before, after|
		if after > before {
			Retained
		} else if after < before {
			Released
		} else {
			Correct
		}

	balanced! : Str, (() => {}) => {}
	balanced! = |label, body!| {
		before = Star.live_alloc_count!()
		body!()
		after = Star.live_alloc_count!()
		verdict = judge_balance(before, after)
		if verdict != Correct {
			crash "${label}: ${Str.inspect(verdict)}, live allocations ${before.to_str()} before and ${after.to_str()} after"
		}
	}

	# --- Generators ---

	small : Fuzz.Generator(U8)
	small = Fuzz.u8_in(0, 12)

	stage_gen : Fuzz.Generator(Stage)
	stage_gen = |state0| {
		{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 13)
		{ value: p, state: state2 } = Fuzz.u8(state1)
		match kind {
			0 => { value: Map(p), state: state2 }
			1 => { value: Index, state: state2 }
			2 => { value: Keep(p), state: state2 }
			3 => { value: Drop(p), state: state2 }
			4 => { value: KeepOks(p), state: state2 }
			5 => { value: KeepErrs(p), state: state2 }
			6 => { value: Take(p % 13), state: state2 }
			7 => { value: DropFirst(p % 13), state: state2 }
			8 => { value: StepBy(p % 5), state: state2 }
			9 => { value: Prepend(p), state: state2 }
			10 => { value: Append(p), state: state2 }
			11 => {
				{ value: more, state: state3 } = Fuzz.list(Fuzz.u8, 6)(state2)
				{ value: Concat(more, p % 2 == 1), state: state3 }
			}
			12 => { value: JoinMap(p / 2, p % 2 == 1), state: state2 }
			_ => { value: Lift, state: state2 }
		}
	}

	source_gen : Fuzz.Generator(Source)
	source_gen = |state0| {
		{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 7)
		{ value: p, state: state2 } = Fuzz.u8(state1)
		value = match kind {
			0 => Listed
			1 => Shared
			2 => Sliced
			3 => Spare
			4 => Exact
			5 => Unknown
			6 => Single(p)
			_ => Empty
		}
		{ value, state: state2 }
	}

	case_gen : Fuzz.Generator(Case)
	case_gen = {
		codes: Fuzz.list(Fuzz.u8, 40),
		source: source_gen,
		stages: Fuzz.list(stage_gen, 6),
		stop: Fuzz.u8_in(0, 48),
		nested: Fuzz.map(Fuzz.u8, |n| n % 2 == 1),
	}.Fuzz

	valid : Case -> Bool
	valid = |case|
		case.codes.len() <= 40 and case.stages.len() <= 8 and case.stop <= 48 and case.stages.all(
			|stage| match stage {
				Concat(more, _) => more.len() <= 6
				Take(n) | DropFirst(n) => n <= 12
				StepBy(s) => s <= 4
				_ => Bool.True
			},
		)

	stage_label : Stage -> Str
	stage_label = |stage| match stage {
		Map(_) => "map"
		Index => "with index"
		Keep(_) => "keep if"
		Drop(_) => "drop if"
		KeepOks(_) => "keep oks"
		KeepErrs(_) => "keep errs"
		Take(0) => "take zero"
		Take(_) => "take first"
		DropFirst(_) => "drop first"
		StepBy(0) => "step zero"
		StepBy(_) => "step by"
		Prepend(_) => "prepended"
		Append(_) => "append"
		Concat(_, Bool.True) => "concat unknown"
		Concat(_, Bool.False) => "concat"
		JoinMap(_, Bool.True) => "join map unknown"
		JoinMap(_, Bool.False) => "join map"
		Lift => "lift"
	}

	source_label : Source -> Str
	source_label = |source| match source {
		Listed => "listed source"
		Shared => "shared source"
		Sliced => "sliced source"
		Spare => "spare capacity source"
		Exact => "exact custom source"
		Unknown => "unknown custom source"
		Single(_) => "single source"
		Empty => "empty source"
	}

	heap : List(U8)
	heap = List.repeat(0.U8, 40).map_with_index(|_, n| U64.to_u8_wrap(n * 7 + 3))

	## Named boundaries shared by both pipeline targets.
	cases : List((Str, Case))
	cases = [
		("empty", { codes: [], source: Listed, stages: [], stop: 0, nested: Bool.False }),
		("empty unknown", { codes: [], source: Unknown, stages: [Map(1)], stop: 1, nested: Bool.True }),
		("single", { codes: [], source: Single(9), stages: [Index, Lift], stop: 1, nested: Bool.False }),
		("take zero", { codes: heap, source: Unknown, stages: [Take(0)], stop: 3, nested: Bool.False }),
		("take beyond", { codes: [1, 2, 3], source: Exact, stages: [Take(12), Map(4)], stop: 2, nested: Bool.True }),
		("take exact", { codes: [1, 2, 3], source: Unknown, stages: [Map(2), Take(3)], stop: 9, nested: Bool.False }),
		("drop beyond", { codes: [1, 2, 3], source: Shared, stages: [DropFirst(12)], stop: 1, nested: Bool.False }),
		("step zero", { codes: heap, source: Shared, stages: [StepBy(0), Append(5)], stop: 4, nested: Bool.True }),
		("step stride", { codes: heap, source: Exact, stages: [DropFirst(1), StepBy(3), Index], stop: 5, nested: Bool.False }),
		("all filtered", { codes: [0, 3, 6, 9], source: Listed, stages: [Keep(0), Prepend(7)], stop: 2, nested: Bool.False }),
		("oks and errs", { codes: heap, source: Shared, stages: [KeepOks(0), Index, KeepErrs(1)], stop: 6, nested: Bool.True }),
		("concat unknown", { codes: [4, 5], source: Exact, stages: [Concat([6, 7, 8], Bool.True), Take(4)], stop: 9, nested: Bool.False }),
		("bracketed empty", { codes: [], source: Empty, stages: [Prepend(1), Append(2), Concat([], Bool.False)], stop: 9, nested: Bool.True }),
		("every stage", { codes: heap, source: Shared, stages: [Map(3), Keep(1), Index, Drop(2), Take(9), StepBy(2), Lift, Concat([1, 2], Bool.False)], stop: 4, nested: Bool.False }),
		("abandoned heap", { codes: heap, source: Unknown, stages: [Map(8), Index], stop: 7, nested: Bool.True }),
		("sliced heap", { codes: heap, source: Sliced, stages: [Drop(1), Index], stop: 40, nested: Bool.True }),
		("spare capacity", { codes: heap, source: Spare, stages: [Take(9), Map(2)], stop: 3, nested: Bool.False }),
	]
}
