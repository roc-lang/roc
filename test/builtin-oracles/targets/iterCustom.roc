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
}).with_goals(PullTrace.goals.append("overestimate").append("mapped"))

target = Star.suite([
	property,
	Bench.workload({
		name: "known-length iterator",
		cases: PullTrace.sizes,
		setup: |n| source({ items: List.repeat("abc", n), hint: Ok(n) }),
		run: List.from_iter,
		max_growth: Linear,
	}),
])
