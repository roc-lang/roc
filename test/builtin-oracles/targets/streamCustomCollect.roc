app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import PullTrace
import PullStream

valid_hint = |n, k| k == n

generator : Fuzz.Generator(PullTrace.Case)
generator = Fuzz.map2(
	PullTrace.items,
	Fuzz.u8,
	|items, k| {
		{ items, hint: if (k % 2 == 0) Ok(items.len()) else Err(Unknown) }
	},
)

check! : PullTrace.Case => {}
check! = |case| {
	_ = PullStream.collect!(case)
	PullStream.walk!(case)
}

test! : PullTrace.Case => Fuzz.Outcome
test! = |case| PullTrace.test!(case, valid_hint, check!)

property = Fuzz.target_with!({
	examples: PullTrace.examples,
	name: "streamCustomCollect",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(PullTrace.goals.append("advance"))

target = Star.suite([
	property,
	Bench.workload!({
		name: "stream collection",
		cases: PullTrace.sizes,
		setup!: |n| PullStream.untraced({ items: List.repeat("abc", n), hint: Ok(n) }),
		run!: Stream.collect!,
		max_growth: Linear,
	}),
])
