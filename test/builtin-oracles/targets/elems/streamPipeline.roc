app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import IterModel
import OraclePolicy

## Differential checker for lazy, effectful `Stream` pipelines. Every callback
## and every custom-source advance records a trace event, and each consumer's
## region requires the exact number of events the lazy model predicts: a
## stage runs once per item it pulls, a stage after `take_first` stops pulling
## once satisfied, and building a stream runs nothing. Items are heap `Str` or
## nested `List(Str)` payloads checked against `IterModel`'s list reference.
Stage : [Map(U8), MapBang(U8), Index, Keep(U8), Drop(U8), Take(U8), DropFirst(U8), Lift]

Case : { codes : List(U8), source : IterModel.Source, stages : List(Stage), stop : U8, nested : Bool }

Shape(a) : IterModel.Shape(a)

reference_stage : Stage -> IterModel.Stage
reference_stage = |stage| match stage {
	Map(k) | MapBang(k) => Map(k)
	Index => Index
	Keep(t) => Keep(t)
	Drop(t) => Drop(t)
	Take(n) => Take(n)
	DropFirst(n) => DropFirst(n)
	Lift => Lift
}

reference : Case -> IterModel.Case
reference = |case| { codes: case.codes, source: case.source, stages: case.stages.map(reference_stage), stop: case.stop, nested: case.nested }

## The trace event a callback stage records, or none for adapters without one.
label : Stage, U64 -> Try(Str, [NoCallback])
label = |stage, i| match stage {
	Map(_) | MapBang(_) | Keep(_) | Drop(_) => Ok("stage ${i.to_str()}")
	_ => Err(NoCallback)
}

custom : List(a), Try(U64, [Unknown]) -> Stream(a)
custom = |items, hint| Stream.custom(
	0,
	hint,
	|i| {
		Star.mark!("advance")
		match items.get(i) {
			Ok(item) => Ok((item, i + 1))
			Err(_) => Err(NoMore)
		}
	},
)

source_stream : Shape(a), List(a), Case -> Stream(a)
source_stream = |shape, shared, case| {
	make = shape.make
	match case.source {
		Listed => Stream.from_iter(case.codes.map(|c| make(c.to_u64())).iter())
		Shared => shared.iter().stream()
		Sliced => Stream.from_iter(case.codes.map(|c| make(c.to_u64())).prepend(make(999)).drop_first(1).iter())
		Spare => Stream.from_iter(List.with_capacity(case.codes.len() + 16).concat(case.codes.map(|c| make(c.to_u64()))).iter())
		Exact => custom(case.codes.map(|c| make(c.to_u64())), Ok(case.codes.len()))
		Unknown => custom(case.codes.map(|c| make(c.to_u64())), Err(Unknown))
		Single(c) => Stream.from_iter(Iter.single(make(c.to_u64())))
		Empty => Stream.from_iter(List.iter([]))
	}
}

apply! : Shape(a), Stream(a), Stage, U64 => Stream(a)
apply! = |shape, s, stage, i| {
	make = shape.make
	code = shape.code
	event = "stage ${i.to_str()}"
	match stage {
		Map(k) => s.map(
			|x| {
				Star.mark!(event)
				make(IterModel.mapped(code(x), k))
			},
		)
		MapBang(k) => s.map!(
			|x| {
				Star.mark!(event)
				make(IterModel.mapped(code(x), k))
			},
		)
		Index => s.with_index().map(|(n, x)| make(IterModel.indexed(n, code(x))))
		Keep(t) => s.keep_if(
			|x| {
				Star.mark!(event)
				IterModel.selected(code(x), t)
			},
		)
		Drop(t) => s.drop_if(
			|x| {
				Star.mark!(event)
				IterModel.selected(code(x), t)
			},
		)
		Take(n) => s.take_first(n.to_u64())
		DropFirst(n) => s.drop_first(n.to_u64())
		Lift => s.stream()
	}
}

build! : Shape(a), List(a), Case => Stream(a)
build! = |shape, shared, case| {
	var $s = source_stream(shape, shared, case)
	var $i = 0
	for stage in case.stages {
		$s = apply!(shape, $s, stage, $i)
		$i = $i + 1
	}
	$s
}

is_custom : Case -> Bool
is_custom = |case| match case.source {
	Exact | Unknown => Bool.True
	_ => Bool.False
}

## The exact number of advances and callback calls a consumer with this
## demand on the output causes, computed before the measured region.
effects : Case, IterModel.Demand -> List((Str, U64))
effects = |case, consumer| {
	model = reference(case)
	ds = IterModel.demands(model, consumer)
	ls = IterModel.layers(model)
	var $out = if (is_custom(case)) [("advance", IterModel.advances(ds.first() ?? crash "demand", case.codes.len()))] else []
	var $i = 0
	for stage in case.stages {
		match label(stage, $i) {
			Ok(event) => {
				input = ls.get($i) ?? crash "layer"
				$out = $out.append((event, IterModel.calls(ds.get($i) ?? crash "demand", input.len())))
			}
			Err(_) => {}
		}
		$i = $i + 1
	}
	$out
}

## Register the counts for the current region before any event occurs.
expect_effects! : List((Str, U64)) => {}
expect_effects! = |counts| {
	for (event, count) in counts {
		Star.count!(event, count)
	}
}

work : Case -> U64
work = |case| case.codes.len() + IterModel.layers(reference(case)).fold(1, |n, layer| n + layer.len() + 1)

expect_budget! : Str, Case, Star.Stats => {}
expect_budget! = |name, case, stats| {
	w = work(case)
	if OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 20 * w + 64 or stats.requested_bytes > 2048 * w + 4096) {
		crash "${name} exceeded its allocation budget for ${w.to_str()} work items: ${Str.inspect(stats)}"
	}
}

expect_items! : Str, List(U64), List(U64) => {}
expect_items! = |name, wanted, got| {
	if IterModel.judge_items(wanted, got) != Correct {
		crash "${name} yielded ${Str.inspect(got)} instead of ${Str.inspect(wanted)}"
	}
}

walk! : Shape(a), Case, Stream(a) => {}
walk! = |shape, case, stream| {
	model = reference(case)
	wanted = IterModel.expected(model)
	limit = case.stop.to_u64()
	initially = IterModel.known(model)
	consumer = if (limit <= wanted.len()) Count(limit) else All
	counts = effects(case, consumer)
	out = Star.measure!(
		"walk",
		|| {
			expect_effects!(counts)
			var $rest = stream
			var $got = []
			var $finished = Bool.False
			while !$finished and $got.len() < limit {
				if $got.len() > wanted.len() {
					crash "Stream.next! yielded more items than the reference"
				}
				hint = Stream.len_if_known($rest)
				if IterModel.judge_walk_hint(initially, wanted.len() - $got.len(), hint) != Correct {
					crash "Stream.len_if_known was ${Str.inspect(hint)} with ${(wanted.len() - $got.len()).to_str()} items to come"
				}
				match Stream.next!($rest) {
					One({ item, rest }) => {
						$got = $got.append((shape.code)(item))
						$rest = rest
					}
					Skip({ rest }) => {
						$rest = rest
					}
					Done => {
						$finished = Bool.True
					}
				}
			}
			{ got: $got, finished: $finished }
		},
	)
	expect_items!("Stream.next! walk", wanted.take_first(limit), out.value.got)
	expect_budget!("walk", case, out.stats)
	if !out.value.finished and limit < wanted.len() {
		Star.mark!("abandoned")
	}
}

check! : Shape(a), Case => {}
check! = |shape, case| {
	model = reference(case)
	wanted = IterModel.expected(model)
	hint = IterModel.expected_hint(model)
	code = shape.code
	# Only a shared source keeps its list here; it is checked after every
	# consumer has run.
	shared = match case.source {
		Shared => case.codes.map(|c| (shape.make)(c.to_u64()))
		_ => []
	}
	built = Star.measure!(
		"build",
		|| {
			# Building runs no effect: neither a source advance nor a callback.
			Star.forbidden!("advance")
			for i in (0.U64).until(case.stages.len()) {
				Star.forbidden!("stage ${i.to_str()}")
			}
			build!(shape, shared, case)
		},
	)
	stream = built.value
	if IterModel.judge_hint(hint, Stream.len_if_known(stream)) != Correct {
		crash "Stream.len_if_known was ${Str.inspect(Stream.len_if_known(stream))}, expected ${Str.inspect(hint)}"
	}
	# Each consumer gets a stream, a reference and effect counts of its own,
	# built inside its balance window, so everything it allocates or releases
	# is accounted for there and nothing outside can legitimately die in it.
	IterModel.balanced!(
		"Stream.collect!",
		|| {
			fresh = build!(shape, shared, case)
			counts = effects(case, All)
			w = IterModel.expected(reference(case))
			out = Star.measure!(
				"collect",
				|| {
					expect_effects!(counts)
					Stream.collect!(fresh)
				},
			)
			expect_items!("Stream.collect!", w, out.value.map(code))
			if IterModel.judge_regrowth(hint, out.stats.reallocs) != Correct {
				crash "collecting a known-length stream regrew its result: ${Str.inspect(out.stats)}"
			}
			expect_budget!("collect", case, out.stats)
		},
	)
	IterModel.balanced!(
		"Stream.fold!",
		|| {
			fresh = build!(shape, shared, case)
			counts = effects(case, All)
			w = IterModel.expected(reference(case))
			steps = w.len()
			out = Star.measure!(
				"fold",
				|| {
					expect_effects!(counts)
					Star.count!("fold step", steps)
					Stream.fold!(
						fresh,
						[],
						|acc, x| {
							Star.mark!("fold step")
							acc.append(code(x))
						},
					)
				},
			)
			expect_items!("Stream.fold!", w, out.value)
			expect_budget!("fold", case, out.stats)
		},
	)
	IterModel.balanced!(
		"Stream.for_each!",
		|| {
			# Every item is visited once, in order: the visit count is a trace
			# rule, and a visit whose item differs from the reference item at
			# its position (from `Stream.with_index`) crashes.
			indexed = build!(shape, shared, case).with_index()
			counts = effects(case, All)
			w = IterModel.expected(reference(case))
			visits = w.len()
			out = Star.measure!(
				"for each",
				|| {
					expect_effects!(counts)
					Star.count!("visit", visits)
					Stream.for_each!(
						indexed,
						|(i, x)| {
							Star.mark!("visit")
							if w.get(i) != Ok(code(x)) {
								crash "Stream.for_each! visited ${Str.inspect(code(x))} at position ${i.to_str()}, expected ${Str.inspect(w.get(i))}"
							}
						},
					)
				},
			)
			expect_budget!("for each", case, out.stats)
		},
	)
	IterModel.balanced!("walk", || walk!(shape, case, build!(shape, shared, case)))
	# A stream is a value: driving copies of it left this one intact.
	expect_items!("a second collection", wanted, Stream.collect!(stream).map(code))
	match case.source {
		Shared => {
			if shared.map(code) != case.codes.map(|c| c.to_u64()) {
				crash "streaming a shared list changed it"
			}
			Star.mark!("shared alias kept")
		}
		_ => {}
	}

	# Deterministic witnesses for the judges and the lazy model.
	if !wanted.is_empty() {
		if IterModel.judge_items(wanted, wanted.drop_last(1)) != WrongItems {
			crash "a lost tail went undetected"
		}
		Star.mark!("mutant:lost tail")
	}
	stale = match hint {
		Ok(_) => Err(Unknown)
		Err(_) => Ok(wanted.len())
	}
	if IterModel.judge_hint(hint, stale) != WrongHint {
		crash "a wrong length hint went undetected"
	}
	Star.mark!("mutant:wrong hint")
	# A stream that pulled its whole source regardless of demand would make a
	# different number of advances than the lazy count registered above.
	limit = case.stop.to_u64()
	walk_demand = if (limit <= wanted.len()) Count(limit) else All
	if is_custom(case) {
		lazy = IterModel.advances(IterModel.demands(model, walk_demand).first() ?? crash "demand", case.codes.len())
		if lazy != case.codes.len() + 1 {
			Star.mark!("mutant:eager pull")
		}
	}
	w = wanted.len() + 1
	if IterModel.judge_balance(w, w + 1) != Retained or IterModel.judge_balance(w, w - 1) != Released {
		crash "an unbalanced release went undetected"
	}
	Star.mark!("mutant:unbalanced release")

	match hint {
		Ok(_) => Star.mark!("known")
		Err(_) => Star.mark!("unknown")
	}
	Star.mark!(shape.name)
	Star.mark!(IterModel.source_label(case.source))
	for stage in case.stages {
		Star.mark!(
			match stage {
				MapBang(_) => "map!"
				_ => IterModel.stage_label(reference_stage(stage))
			},
		)
	}
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if !IterModel.valid(reference(case)) {
		return Fuzz.reject
	}
	Star.expect_no_leaks!(
		|| {
			if case.nested {
				check!(IterModel.nested_shape, case)
			} else {
				check!(IterModel.str_shape, case)
			}
		},
	)
	Fuzz.keep
}

stage_gen : Fuzz.Generator(Stage)
stage_gen = |state0| {
	{ value: kind, state: state1 } = state0.u64_in_inclusive_range(0, 7)
	{ value: p, state: state2 } = Fuzz.u8(state1)
	value = match kind {
		0 => Map(p)
		1 => MapBang(p)
		2 => Index
		3 => Keep(p)
		4 => Drop(p)
		5 => Take(p % 13)
		6 => DropFirst(p % 13)
		_ => Lift
	}
	{ value, state: state2 }
}

generator : Fuzz.Generator(Case)
generator = {
	codes: Fuzz.list(Fuzz.u8, 40),
	source: IterModel.source_gen,
	stages: Fuzz.list(stage_gen, 6),
	stop: Fuzz.u8_in(0, 48),
	nested: Fuzz.map(Fuzz.u8, |n| n % 2 == 1),
}.Fuzz

cases : List((Str, Case))
cases = [
	("empty", { codes: [], source: Listed, stages: [], stop: 0, nested: Bool.False }),
	("empty custom", { codes: [], source: Exact, stages: [Map(1)], stop: 2, nested: Bool.True }),
	("single", { codes: [], source: Single(4), stages: [MapBang(2), Lift, Index], stop: 1, nested: Bool.False }),
	("take zero", { codes: IterModel.heap, source: Unknown, stages: [Map(3), Take(0), Map(4)], stop: 3, nested: Bool.False }),
	("take stops pulling", { codes: IterModel.heap, source: Exact, stages: [Keep(1), Take(3), MapBang(5)], stop: 9, nested: Bool.True }),
	("take everything", { codes: [1, 2, 3], source: Unknown, stages: [Take(3), Map(1)], stop: 9, nested: Bool.False }),
	("take more", { codes: [1, 2, 3], source: Exact, stages: [Take(12)], stop: 3, nested: Bool.False }),
	("drop beyond", { codes: [1, 2, 3], source: Shared, stages: [DropFirst(12), Map(0)], stop: 2, nested: Bool.True }),
	("drop then take", { codes: IterModel.heap, source: Unknown, stages: [Drop(2), DropFirst(2), Take(4), Index], stop: 2, nested: Bool.False }),
	("all filtered", { codes: [0, 3, 6, 9], source: Exact, stages: [Keep(0), MapBang(1)], stop: 5, nested: Bool.False }),
	("abandoned heap", { codes: IterModel.heap, source: Exact, stages: [Map(8), Index, Lift], stop: 7, nested: Bool.True }),
	("shared lift", { codes: IterModel.heap, source: Shared, stages: [Lift, Drop(0), Take(12)], stop: 40, nested: Bool.False }),
	("sliced", { codes: IterModel.heap, source: Sliced, stages: [Keep(2), MapBang(1)], stop: 40, nested: Bool.True }),
	("spare capacity", { codes: IterModel.heap, source: Spare, stages: [Take(5)], stop: 2, nested: Bool.False }),
	("empty source", { codes: [5], source: Empty, stages: [Keep(1)], stop: 1, nested: Bool.True }),
	("listed heap", { codes: [4, 8, 15, 16, 23, 42], source: Listed, stages: [Map(6), DropFirst(1)], stop: 3, nested: Bool.False }),
]

property = Fuzz.target_with!({
	examples: cases.map(|(name, case)| Fuzz.example({ name, revision: "1", make: || case })),
	name: "elemsStreamPipeline",
	generator,
	test!,
	show: Str.inspect,
}).with_goals([
	"build",
	"collect",
	"fold",
	"for each",
	"walk",
	"known",
	"unknown",
	"abandoned",
	"shared alias kept",
	"str",
	"nested",
	"listed source",
	"shared source",
	"sliced source",
	"spare capacity source",
	"exact custom source",
	"unknown custom source",
	"single source",
	"empty source",
	"map",
	"map!",
	"with index",
	"keep if",
	"drop if",
	"take zero",
	"take first",
	"drop first",
	"lift",
	"mutant:lost tail",
	"mutant:wrong hint",
	"mutant:eager pull",
	"mutant:unbalanced release",
])

bench_stream : U64 -> Stream(Str)
bench_stream = |n| {
	{ make, code, .. } = IterModel.str_shape
	Stream.custom(
		0,
		Ok(n),
		|i| if (i < n) Ok((make(6), i + 1)) else Err(NoMore),
	)
		.map(|x| make(IterModel.mapped(code(x), 1)))
		.keep_if(|x| IterModel.selected(code(x), 2))
		.with_index()
		.map(|(idx, x)| make(IterModel.indexed(idx, code(x))))
}

target = Star.suite([
	property,
	Bench.workload!({
		name: "collect a three-stage stream",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup!: |n| bench_stream(n),
		run!: Stream.collect!,
		max_growth: Linear,
	}),
	Bench.workload!({
		name: "take_first(1) of a three-stage stream",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup!: |n| bench_stream(n),
		run!: |s| Stream.collect!(s.take_first(1)),
		max_growth: Constant,
	}),
	Bench.workload!({
		name: "fold! a three-stage stream",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup!: |n| bench_stream(n),
		run!: |s| Stream.fold!(s, 0.U64, |acc, _| acc + 1),
		max_growth: Linear,
	}),
	Bench.workload!({
		name: "for_each! a three-stage stream",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup!: |n| bench_stream(n),
		run!: |s| Stream.for_each!(s, |_| {}),
		max_growth: Linear,
	}),
	Bench.workload!({
		name: "drop_first then collect! a stream",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup!: |n| (bench_stream(n), n // 2),
		run!: |(s, half)| Stream.collect!(s.drop_first(half)),
		max_growth: Linear,
	}),
	Bench.workload!({
		name: "map! then collect! a stream",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup!: |n| bench_stream(n),
		run!: |s| Stream.collect!(s.map!(|x| x)),
		max_growth: Linear,
	}),
])
