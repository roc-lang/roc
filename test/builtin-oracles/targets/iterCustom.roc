app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import PullTrace
import OraclePolicy

## Iter.custom accepts an upper bound. Underestimates violate the
## documented precondition and have no defined result to compare.
valid_hint = |n, k| k >= n and k <= n + 127

generator = PullTrace.generator

source : PullTrace.Case -> Iter(PullTrace.Item)
source = |case| Iter.custom(
	0,
	case.hint,
	|index| match case.items.get(index) {
		Ok(value) => Ok(({ index, value }, index + 1))
		Err(_) => Err(NoMore)
	},
)

check! : PullTrace.Case => {}
check! = |case| {
	xs = case.items
	n = xs.len()
	direct = source(case)
	collected = Star.measure!("collect", || List.from_iter(direct))
	PullTrace.check!(case, collected.value, collected.stats)
	transformed = source(case).map(|item| item.value)
	mapped = Star.measure!("mapped", || List.from_iter(transformed))
	if mapped.value != xs {
		crash "mapped iterator changed the payloads"
	}
	if OraclePolicy.lss_violated(mapped.stats.allocs + mapped.stats.reallocs > 12 * n + 16 or mapped.stats.requested_bytes > 1280 * n + 64 * (case.hint ?? 0) + 1024) {
		crash "mapped iterator exceeded its budget"
	}
	var $rest = source(case)
	var $pulled = 0.U64
	while Bool.True {
		PullTrace.check_hint!(case.hint, $pulled, Iter.len_if_known($rest))
		match Iter.next($rest) {
			One({ item, rest }) => {
				PullTrace.check_item!(xs, $pulled, item)
				$pulled = $pulled + 1
				$rest = rest
			}
			Skip(_) => crash "unexpected skip"
			Done => break
		}
	}
	if $pulled != n {
		crash "iterator ended early"
	}
	match Iter.next($rest) {
		Done => Star.mark!("repeated Done")
		_ => crash "a finished iterator produced another step"
	}

	# Branching `Iter.custom` DAG over 23/24B and seamless-sliced `Str` captures.
	ch23 = Str.from_utf8([('a' + (n % 26).to_u8_wrap())]) ?? "a"
	ch24 = Str.from_utf8([('A' + (n % 26).to_u8_wrap())]) ?? "A"
	cap23 = Str.with_capacity(23).concat(ch23.repeat(23))
	cap24 = Str.with_capacity(24).concat(ch24.repeat(24))
	owner = "<custom-parent:${cap24}:end>"
	slice = (owner.drop_first_bytes(15) ?? crash "prefix").drop_last_bytes(5) ?? crash "suffix"
	owner_snap = owner.to_utf8()

	dag = Iter.custom(
		0,
		case.hint,
		|index| match xs.get(index) {
			Ok(value) => Ok(("${cap23}|${slice}|${value}", index + 1))
			Err(_) => Err(NoMore)
		},
	).map(|s| "${cap24}:${s}")
	want_dag = xs.map(|v| "${cap24}:${cap23}|${cap24}|${v}")
	dag_first = dag.first()
	dag_collect : List(Str)
	dag_collect = dag.collect()
	if dag_first != want_dag.first().map_err(|_| IterWasEmpty) or dag_collect != want_dag {
		crash "branching custom DAG disagreed with reference"
	}
	match Iter.next(dag) {
		One({ item, rest }) => {
			tail = want_dag.drop_first(1)
			if Ok(item) != want_dag.first() {
				crash "custom DAG next head disagreed"
			}
			r_first = rest.first()
			r_collect : List(Str)
			r_collect = rest.collect()
			r_list = List.from_iter(rest)
			if r_first != tail.first().map_err(|_| IterWasEmpty) or r_collect != tail or r_list != tail {
				crash "custom DAG rest continuation disagreed"
			}
			if !tail.is_empty() {
				Star.mark!("branching custom rest")
			}
		}
		Done => {
			if !want_dag.is_empty() {
				crash "custom DAG ended early"
			}
		}
		Skip(_) => crash "unexpected skip in custom DAG"
	}
	if owner.to_utf8() != owner_snap or slice != cap24 {
		crash "custom DAG corrupted captured strings"
	}
	Star.mark!("branching custom dag")
}

test! : PullTrace.Case => Fuzz.Outcome
test! = |case| PullTrace.test!(case, valid_hint, check!)

property = Fuzz.target_with!({
	examples: PullTrace.examples.concat([
		PullTrace.example("overestimate", PullTrace.sample, Ok(132)),
		PullTrace.example("empty reservation", [], Ok(127)),
	]),
	name: "iterCustom",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(PullTrace.goals.append("overestimate").append("mapped").append("branching custom dag").append("branching custom rest"))

target = Star.suite([
	property,
	Bench.workload({
		name: "known-length iterator",
		cases: PullTrace.sizes,
		setup: |n| source({ items: List.repeat("abc", n), hint: Ok(n) }),
		run: List.from_iter,
		max_growth: Linear,
	}),
	Bench.workload({
		name: "Iter.custom cartesian product",
		cases: [8.U64, 16, 32, 64, 128],
		setup: |n| (
			Iter.custom(0.U64, Ok(n), |i| if (i < n) Ok((i, i + 1)) else Err(NoMore)),
			Iter.custom(0.U64, Ok(n), |j| if (j < n) Ok((j, j + 1)) else Err(NoMore)),
		),
		run: |(left, right)| List.from_iter(left.join_map(|x| right.map(|y| (x, y)))),
		measure: Bench.output(List.len),
		max_growth: Linear,
	}),
])
