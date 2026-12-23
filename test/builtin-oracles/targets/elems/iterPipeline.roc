app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import IterModel
import OraclePolicy

## Differential checker for lazy `Iter` pipelines. A generated case picks a
## source (an owned or shared list, a custom producer with an exact or unknown
## length, `Iter.single`, an empty list) and up to six adapters, over heap
## `Str` items or nested `List(Str)` items. Every consumer runs on the same
## persistent pipeline value and is compared with `IterModel`, which applies
## each stage to a list of codes with plain loops. Each consumer releases
## everything it allocated before the next one starts.
Case : IterModel.Case

Shape(a) : IterModel.Shape(a)

custom : List(a), Try(U64, [Unknown]) -> Iter(a)
custom = |items, hint| Iter.custom(
	0,
	hint,
	|i| match items.get(i) {
		Ok(item) => Ok((item, i + 1))
		Err(_) => Err(NoMore)
	},
)

guarded_custom : List(a), Try(U64, [Unknown]), U64 -> Iter(a)
guarded_custom = |items, hint, max_advances| Iter.custom(
	0,
	hint,
	|i| {
		if i >= max_advances {
			crash "Iter pulled advance #${i.to_str()} beyond demand limit ${max_advances.to_str()}"
		}
		match items.get(i) {
			Ok(item) => Ok((item, i + 1))
			Err(_) => Err(NoMore)
		}
	},
)

source_codes : Case -> List(U8)
source_codes = |case| match case.source {
	Empty => []
	Single(c) => [c]
	_ => case.codes
}

build_guarded : Shape(a), Case, U64 -> Iter(a)
build_guarded = |shape, case, max_advances| {
	make = shape.make
	codes = source_codes(case)
	hint = match case.source {
		Unknown => Err(Unknown)
		_ => Ok(codes.len())
	}
	src = guarded_custom(codes.map(|c| make(c.to_u64())), hint, max_advances)
	case.stages.fold(src, |it, stage| apply(shape, it, stage))
}

source_iter : Shape(a), List(a), Case -> Iter(a)
source_iter = |shape, shared, case| {
	make = shape.make
	match case.source {
		Listed => case.codes.map(|c| make(c.to_u64())).iter()
		Shared => shared.iter()
		Sliced => case.codes.map(|c| make(c.to_u64())).prepend(make(999)).drop_first(1).iter()
		Spare => List.with_capacity(case.codes.len() + 16).concat(case.codes.map(|c| make(c.to_u64()))).iter()
		Exact => custom(case.codes.map(|c| make(c.to_u64())), Ok(case.codes.len()))
		Unknown => custom(case.codes.map(|c| make(c.to_u64())), Err(Unknown))
		Single(c) => Iter.single(make(c.to_u64()))
		Empty => {
			empty : Iter(a)
			empty = Iter.empty()
			if Iter.len_if_known(empty) != Ok(0) or !List.from_iter(empty).is_empty() or !Iter.first(empty).is_err() {
				crash "Iter.empty was not empty"
			}
			empty
		}
	}
}

split : Shape(a), U8 -> (a -> Try(a, a))
split = |shape, t| |x| match IterModel.sorted((shape.code)(x), t) {
	Ok(v) => Ok((shape.make)(v))
	Err(v) => Err((shape.make)(v))
}

apply : Shape(a), Iter(a), IterModel.Stage -> Iter(a)
apply = |shape, it, stage| {
	make = shape.make
	code = shape.code
	match stage {
		Map(k) => it.map(|x| make(IterModel.mapped(code(x), k)))
		Index => it.with_index().map(|(i, x)| make(IterModel.indexed(i, code(x))))
		Keep(t) => it.keep_if(|x| IterModel.selected(code(x), t))
		Drop(t) => it.drop_if(|x| IterModel.selected(code(x), t))
		KeepOks(t) => it.keep_oks(split(shape, t))
		KeepErrs(t) => it.keep_errs(split(shape, t))
		Take(n) => it.take_first(n.to_u64())
		DropFirst(n) => it.drop_first(n.to_u64())
		StepBy(s) => it.step_by(s.to_u64())
		Prepend(c) => it.prepended(make(c.to_u64()))
		Append(c) => it.append(make(c.to_u64()))
		Concat(more, unknown) => {
			items = more.map(|c| make(c.to_u64()))
			it.concat(if (unknown) custom(items, Err(Unknown)) else items.iter())
		}
		JoinMap(t, unknown) => it.join_map(
			|x| {
				items = IterModel.joined(code(x), t).map(make)
				if (unknown) custom(items, Err(Unknown)) else items.iter()
			},
		)
		Lift => it.iter()
	}
}

build : Shape(a), List(a), Case -> Iter(a)
build = |shape, shared, case| case.stages.fold(source_iter(shape, shared, case), |it, stage| apply(shape, it, stage))

## Items that flow through any stage plus source length for Skip/nested stages.
work : Case -> U64
work = |case| source_codes(case).len() + IterModel.layers(case).fold(1, |n, layer| n + layer.len() + 1)

## Each pulled item may need a fresh step closure per stage and a new payload
## from a transforming stage (up to 2 heap strings for nested_shape).
over_budget : Case, Star.Stats -> Bool
over_budget = |case, stats| {
	w = work(case)
	OraclePolicy.lss_violated(stats.allocs + stats.reallocs > 20 * w + 64 or stats.requested_bytes > 2048 * w + 4096)
}

expect_budget! : Str, Case, Star.Stats => {}
expect_budget! = |label, case, stats| {
	if over_budget(case, stats) {
		crash "${label} exceeded its allocation budget for ${work(case).to_str()} work items: ${Str.inspect(stats)}"
	}
}

expect_items! : Str, List(U64), List(U64) => {}
expect_items! = |label, wanted, got| {
	if IterModel.judge_items(wanted, got) != Correct {
		crash "${label} yielded ${Str.inspect(got)} instead of ${Str.inspect(wanted)}"
	}
}

## Words carry the item's position, so a tie in `min`/`max` shows which item
## won, and `plus`/`times` render their grouping.
word_texts : List(U64) -> List(Str)
word_texts = |codes| codes.map_with_index(|c, i| "${i.to_str()}:${IterModel.text(c)}")

sum_ref : List(U64) -> Str
sum_ref = |codes| match word_texts(codes) {
	[] => "default"
	[first, .. as rest] => rest.fold(first, |acc, t| "(${acc}+${t})")
}

product_ref : List(U64) -> Try(Str, [IterWasEmpty])
product_ref = |codes| match word_texts(codes) {
	[] => Err(IterWasEmpty)
	[first, .. as rest] => Ok(rest.fold(first, |acc, t| "(${acc}*${t})"))
}

## The first item with the extreme code, or the last one when `last_tie`.
extreme_ref : List(U64), (U64, U64 -> Bool), Bool -> Try(Str, [IterWasEmpty])
extreme_ref = |codes, better, last_tie| {
	texts = word_texts(codes)
	var $best = Err(IterWasEmpty)
	var $best_code = 0
	var $i = 0
	for c in codes {
		take = match $best {
			Err(_) => Bool.True
			Ok(_) => better(c, $best_code) or (last_tie and c == $best_code)
		}
		if take {
			$best = Ok(texts.get($i) ?? crash "text")
			$best_code = c
		}
		$i = $i + 1
	}
	$best
}

check_words! : Shape(a), Case, Iter(a) => {}
check_words! = |shape, case, pipeline| {
	wanted = IterModel.expected(case)
	word = shape.word
	words = pipeline.with_index().map(|(i, x)| word(i, x))
	IterModel.balanced!(
		"sum",
		|| {
			out = Star.measure!("sum", || words.sum())
			if IterModel.word_text(out.value) != sum_ref(wanted) {
				crash "Iter.sum combined ${Str.inspect(IterModel.word_text(out.value))}, expected ${Str.inspect(sum_ref(wanted))}"
			}
			expect_budget!("sum", case, out.stats)
		},
	)
	IterModel.balanced!(
		"product",
		|| {
			out = Star.measure!("product", || words.product())
			if out.value.map_ok(IterModel.word_text) != product_ref(wanted) {
				crash "Iter.product disagreed with the reference"
			}
			expect_budget!("product", case, out.stats)
		},
	)
	IterModel.balanced!(
		"min and max",
		|| {
			low = Star.measure!("min", || words.min())
			high = Star.measure!("max", || words.max())
			if low.value.map_ok(IterModel.word_text) != extreme_ref(wanted, |a, b| a < b, Bool.False) {
				crash "Iter.min did not return the first smallest item"
			}
			if high.value.map_ok(IterModel.word_text) != extreme_ref(wanted, |a, b| a > b, Bool.False) {
				crash "Iter.max did not return the first largest item"
			}
			expect_budget!("min", case, low.stats)
			expect_budget!("max", case, high.stats)
		},
	)
	if !wanted.is_empty() {
		if sum_ref(wanted) == "(default+${sum_ref(wanted)})" or IterModel.word_text(words.sum()) == "(default+${sum_ref(wanted)})" {
			crash "a sum seeded with default went undetected"
		}
		Star.mark!("mutant:seeded sum")
	}
	if extreme_ref(wanted, |a, b| a < b, Bool.True) != extreme_ref(wanted, |a, b| a < b, Bool.False) {
		if words.min().map_ok(IterModel.word_text) == extreme_ref(wanted, |a, b| a < b, Bool.True) {
			crash "a minimum that keeps the last tie went undetected"
		}
		Star.mark!("mutant:last tie")
	}
}

walk! : Shape(a), Case, Iter(a) => {}
walk! = |shape, case, pipeline| {
	wanted = IterModel.expected(case)
	initially = IterModel.known(case)
	limit = case.stop.to_u64()
	var $rest = pipeline
	var $got = []
	var $finished = Bool.False
	while !$finished and $got.len() < limit {
		if $got.len() > wanted.len() {
			crash "Iter.next yielded more items than the reference"
		}
		hint = Iter.len_if_known($rest)
		if IterModel.judge_walk_hint(initially, wanted.len() - $got.len(), hint) != Correct {
			crash "Iter.len_if_known was ${Str.inspect(hint)} with ${(wanted.len() - $got.len()).to_str()} items to come"
		}
		match Iter.next($rest) {
			One({ item, rest }) => {
				$got = $got.append((shape.code)(item))
				$rest = rest
			}
			Skip({ rest }) => {
				Star.mark!("skip")
				$rest = rest
			}
			Done => {
				$finished = Bool.True
			}
		}
	}
	expect_items!("Iter.next walk", wanted.take_first(limit), $got)
	if $finished {
		after = Iter.next($rest)
		match after {
			Done => Star.mark!("repeated done")
			_ => crash "a finished iterator produced another step"
		}
	} else if limit < wanted.len() {
		Star.mark!("abandoned")
	}
}

## Branching `Iter` DAGs (`Iter.first` + `Iter.collect` + `Iter.next` `rest`
## consumed multiple ways) with heap-capturing closures over 23/24B boundary
## and seamless-sliced `Str` (`RM+D` #7).
check_branching_dag! : Shape(a), Case, Iter(a) => {}
check_branching_dag! = |shape, case, pipeline| {
	wanted = IterModel.expected(case)
	code = shape.code
	seed = case.stop.to_u64() + case.codes.len()
	tag23 = IterModel.boundary_str(seed, 23)
	tag24 = IterModel.boundary_str(seed + 1, 24)
	{ owner, slice, expected: slice_text } = IterModel.sliced_capture(seed + 2)
	owner_snap = owner.to_utf8()

	mapped_dag = pipeline.map(
		|x| {
			c = code(x)
			tag = if (c % 2 == 0) tag23 else tag24
			"${tag}|${slice}|${c.to_str()}"
		},
	)
	filtered_dag = mapped_dag.keep_if(|s| s.contains(slice_text))
	want_mapped = wanted.map(
		|c| {
			tag = if (c % 2 == 0) tag23 else tag24
			"${tag}|${slice_text}|${c.to_str()}"
		},
	)

	b_first = mapped_dag.first()
	b_collect : List(Str)
	b_collect = mapped_dag.collect()
	f_first = filtered_dag.first()
	f_collect : List(Str)
	f_collect = filtered_dag.collect()

	if b_first != want_mapped.first().map_err(|_| IterWasEmpty) or b_collect != want_mapped {
		crash "branching mapped DAG disagreed with reference"
	}
	if f_first != want_mapped.first().map_err(|_| IterWasEmpty) or f_collect != want_mapped {
		crash "branching filtered DAG disagreed with reference"
	}

	# Advance to the first element with `Iter.next`, then branch `rest`
	# into `first`, `collect`, and `List.from_iter` simultaneously.
	var $cursor = mapped_dag
	var $stepped = Done
	while Bool.True {
		match Iter.next($cursor) {
			One(pair) => {
				$stepped = One(pair)
				break
			}
			Skip({ rest }) => {
				$cursor = rest
			}
			Done => {
				$stepped = Done
				break
			}
		}
	}
	match $stepped {
		Done => {
			if !want_mapped.is_empty() {
				crash "branching DAG next ended prematurely"
			}
		}
		One({ item, rest }) => {
			want_tail = want_mapped.drop_first(1)
			if Ok(item) != want_mapped.first() {
				crash "branching DAG next head disagreed"
			}
			r_first = rest.first()
			r_collect : List(Str)
			r_collect = rest.collect()
			r_list = List.from_iter(rest)
			if r_first != want_tail.first().map_err(|_| IterWasEmpty) or r_collect != want_tail or r_list != want_tail {
				crash "branching rest continuation disagreed with reference"
			}
			if !want_tail.is_empty() {
				Star.mark!("branching rest")
				if r_collect == want_mapped {
					crash "rest repeating head went undetected"
				}
				Star.mark!("mutant:branching rest")
			}
		}
	}
	if owner.to_utf8() != owner_snap or slice != slice_text {
		crash "branching DAG corrupted captured 23/24B or sliced string"
	}
	Star.mark!("branching dag")
}

check! : Shape(a), Case => {}
check! = |shape, case| {
	wanted = IterModel.expected(case)
	hint = IterModel.expected_hint(case)
	code = shape.code
	shared = case.codes.map(|c| (shape.make)(c.to_u64()))
	pipeline = build(shape, shared, case)

	if IterModel.judge_hint(hint, pipeline.len_if_known()) != Correct {
		crash "Iter.len_if_known was ${Str.inspect(pipeline.len_if_known())}, expected ${Str.inspect(hint)}"
	}
	IterModel.balanced!(
		"List.from_iter",
		|| {
			out = Star.measure!("collect", || List.from_iter(pipeline))
			expect_items!("List.from_iter", wanted, out.value.map(code))
			if IterModel.judge_regrowth(hint, out.stats.reallocs) != Correct {
				crash "collecting a known-length pipeline regrew its result: ${Str.inspect(out.stats)}"
			}
			expect_budget!("collect", case, out.stats)
		},
	)
	IterModel.balanced!(
		"Iter.collect",
		|| {
			out = Star.measure!(
				"collect method",
				|| {
					got : List(_)
					got = pipeline.collect()
					got
				},
			)
			expect_items!("Iter.collect", wanted, out.value.map(code))
			expect_budget!("collect method", case, out.stats)
		},
	)
	IterModel.balanced!(
		"Iter.fold",
		|| {
			out = Star.measure!("fold", || pipeline.fold([], |acc, x| acc.append(code(x))))
			expect_items!("Iter.fold", wanted, out.value)
			expect_budget!("fold", case, out.stats)
		},
	)
	IterModel.balanced!(
		"Iter.first",
		|| {
			out = Star.measure!("first", || pipeline.first())
			if out.value.map_ok(code) != wanted.first().map_err(|_| IterWasEmpty) {
				crash "Iter.first disagreed with the reference"
			}
			expect_budget!("first", case, out.stats)
		},
	)
	# Verify pull-demand laziness: neither `first`, `walk` up to `stop`, nor
	# `collect` (with `Take`/`StepBy(0)`) may pull past IterModel's demand.
	src_len = source_codes(case).len()
	first_consumer = if (wanted.is_empty()) All else Count(1)
	first_demand = IterModel.demands(case, first_consumer).first() ?? All
	first_limit = IterModel.advances(first_demand, src_len)
	if build_guarded(shape, case, first_limit).first().map_ok(code) != wanted.first().map_err(|_| IterWasEmpty) {
		crash "guarded Iter.first disagreed with reference"
	}
	all_demand = IterModel.demands(case, All).first() ?? All
	all_limit = IterModel.advances(all_demand, src_len)
	if List.from_iter(build_guarded(shape, case, all_limit)).map(code) != wanted {
		crash "guarded List.from_iter disagreed with reference"
	}
	walk_limit_steps = case.stop.to_u64()
	walk_consumer = if (walk_limit_steps <= wanted.len()) Count(walk_limit_steps) else All
	walk_demand = IterModel.demands(case, walk_consumer).first() ?? All
	walk_max_adv = IterModel.advances(walk_demand, src_len)
	walk!(shape, case, build_guarded(shape, case, walk_max_adv))
	if first_limit < src_len + 1 {
		Star.mark!("lazy short-circuit")
		if IterModel.advances(All, src_len) <= first_limit {
			crash "eager pull would not have exceeded first_limit"
		}
		Star.mark!("mutant:eager pull")
	}
	IterModel.balanced!("words", || check_words!(shape, case, pipeline))
	IterModel.balanced!("walk", || walk!(shape, case, pipeline))
	IterModel.balanced!("branching DAG", || check_branching_dag!(shape, case, pipeline))
	IterModel.balanced!(
		"Iter.stream",
		|| {
			lifted = pipeline.stream()
			if Stream.len_if_known(lifted) != hint {
				crash "Iter.stream changed the length hint"
			}
			out = Star.measure!("stream", || Stream.collect!(lifted))
			expect_items!("Iter.stream", wanted, out.value.map(code))
			expect_budget!("stream", case, out.stats)
		},
	)
	# The pipeline is a value: consuming it again replays the same items.
	expect_items!("a second collection", wanted, List.from_iter(pipeline).map(code))
	match case.source {
		Shared => {
			if shared.map(code) != case.codes.map(|c| c.to_u64()) {
				crash "iterating a shared list changed it"
			}
			Star.mark!("shared alias kept")
			match case.codes.first() {
				Ok(c) => {
					changed = shared.drop_first(1).prepend((shape.make)(c.to_u64() + 1))
					if changed.map(code) == case.codes.map(|x| x.to_u64()) {
						crash "a write through the shared list went undetected"
					}
					Star.mark!("mutant:changed alias")
				}
				Err(_) => {}
			}
		}
		_ => {}
	}

	# Deterministic witnesses: each realistic defect, applied to a copy of a
	# correct observation, must be rejected by the same judges.
	if !wanted.is_empty() {
		if IterModel.judge_items(wanted, wanted.drop_last(1)) != WrongItems {
			crash "a lost tail went undetected"
		}
		Star.mark!("mutant:lost tail")
	}
	match wanted {
		[a, b, ..] if a != b => {
			if IterModel.judge_items(wanted, (wanted.set(1, a) ?? wanted)) != WrongItems {
				crash "a repeated item went undetected"
			}
			Star.mark!("mutant:repeated item")
		}
		_ => {}
	}
	stale = match hint {
		Ok(_) => Err(Unknown)
		Err(_) => Ok(wanted.len())
	}
	if IterModel.judge_hint(hint, stale) != WrongHint {
		crash "a wrong length hint went undetected"
	}
	Star.mark!("mutant:wrong hint")
	match hint {
		Ok(n) if n >= 2 => {
			if IterModel.judge_regrowth(hint, 1) != Regrown {
				crash "regrowth past a known length went undetected"
			}
			Star.mark!("mutant:ignored hint")
		}
		_ => {}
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
	if wanted.is_empty() {
		Star.mark!("empty output")
	}
	Star.mark!(shape.name)
	Star.mark!(IterModel.source_label(case.source))
	for stage in case.stages {
		Star.mark!(IterModel.stage_label(stage))
	}
}

test! : Case => Fuzz.Outcome
test! = |case| {
	if !IterModel.valid(case) {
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

extra_cases : List((Str, Case))
extra_cases = [
	("ties", { codes: [5, 2, 9, 2, 9, 5], source: Listed, stages: [Lift], stop: 3, nested: Bool.False }),
	("prepend to heap", { codes: [1, 2, 3], source: Listed, stages: [Prepend(9), Index], stop: 2, nested: Bool.False }),
	("oks alone", { codes: IterModel.heap, source: Exact, stages: [KeepOks(1), Map(2)], stop: 4, nested: Bool.True }),
	("errs alone", { codes: IterModel.heap, source: Spare, stages: [KeepErrs(0)], stop: 40, nested: Bool.False }),
	("leading skip", { codes: [0, 1, 2], source: Listed, stages: [Keep(0)], stop: 1, nested: Bool.False }),
	("join map", { codes: IterModel.heap, source: Shared, stages: [JoinMap(1, Bool.False), Index], stop: 7, nested: Bool.False }),
	("join map unknown", { codes: IterModel.heap, source: Exact, stages: [Keep(0), JoinMap(2, Bool.True), Take(9)], stop: 5, nested: Bool.True }),
	("join map to nothing", { codes: [0, 3, 6, 9], source: Listed, stages: [JoinMap(0, Bool.False), Append(4)], stop: 2, nested: Bool.False }),
	("join map of empty", { codes: [], source: Empty, stages: [JoinMap(1, Bool.True), Prepend(4)], stop: 2, nested: Bool.True }),
	("join map twice", { codes: IterModel.heap, source: Unknown, stages: [JoinMap(1, Bool.False), JoinMap(2, Bool.True), DropFirst(3)], stop: 20, nested: Bool.False }),
	("nested ties", { codes: [9, 1, 9, 1], source: Exact, stages: [Map(0)], stop: 9, nested: Bool.True }),
]

property = Fuzz.target_with!({
	examples: IterModel.cases.concat(extra_cases).map(|(name, case)| Fuzz.example({ name, revision: "1", make: || case })),
	name: "elemsIterPipeline",
	generator: IterModel.case_gen,
	test!,
	show: Str.inspect,
}).with_goals([
	"collect",
	"collect method",
	"fold",
	"first",
	"sum",
	"product",
	"min",
	"max",
	"stream",
	"known",
	"unknown",
	"empty output",
	"skip",
	"abandoned",
	"repeated done",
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
	"with index",
	"keep if",
	"drop if",
	"keep oks",
	"keep errs",
	"take zero",
	"take first",
	"drop first",
	"step zero",
	"step by",
	"prepended",
	"append",
	"concat",
	"concat unknown",
	"join map",
	"join map unknown",
	"lift",
	"mutant:lost tail",
	"mutant:repeated item",
	"mutant:wrong hint",
	"mutant:ignored hint",
	"mutant:unbalanced release",
	"mutant:changed alias",
	"mutant:seeded sum",
	"mutant:last tie",
	"lazy short-circuit",
	"mutant:eager pull",
	"branching dag",
	"branching rest",
	"mutant:branching rest",
])

bench_iter : U64 -> Iter(Str)
bench_iter = |n| {
	{ make, code, .. } = IterModel.str_shape
	Iter.custom(0.U64, Ok(n), |i| if (i < n) Ok((make(6), i + 1)) else Err(NoMore))
		.map(|x| make(IterModel.mapped(code(x), 1)))
		.keep_if(|x| IterModel.selected(code(x), 2))
		.with_index()
		.map(|(idx, x)| make(IterModel.indexed(idx, code(x))))
		.step_by(2)
}

target = Star.suite([
	property,
	Bench.workload({
		name: "collect a four-stage pipeline",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192, 16384, 32768],
		setup: bench_iter,
		run: List.from_iter,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "first of a four-stage pipeline",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup: bench_iter,
		run: Iter.first,
		max_growth: Constant,
	}),
	Bench.workload({
		name: "take_first(1) of a four-stage pipeline",
		cases: [256.U64, 512, 1024, 2048, 4096, 8192],
		setup: bench_iter,
		run: |it| List.from_iter(it.take_first(1)),
		max_growth: Constant,
	}),
	Bench.workload({
		name: "Iter.join_map over many pieces",
		cases: [64.U64, 128, 256, 512, 1024, 2048],
		setup: |n| (0.U64).until(n).join_map(|i| (i..<(i + 8)).iter()),
		run: List.from_iter,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "left-nested Iter.concat",
		cases: [64.U64, 128, 256, 512, 1024, 2048],
		setup: |n| (0.U64).until(n).fold(Iter.empty(), |acc, i| acc.concat(Iter.single(i))),
		run: List.from_iter,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "right-nested Iter.concat",
		cases: [64.U64, 128, 256, 512, 1024, 2048],
		setup: |n| {
			var $acc = Iter.empty()
			var $i = n
			while $i > 0 {
				$i = $i - 1
				$acc = Iter.single($i).concat($acc)
			}
			$acc
		},
		run: List.from_iter,
		max_growth: Linear,
	}),
])
