app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.11.0/CYVGuRE8tBu5sCEK7mb8oXMksFtoehJiGtaqVx4FagCc.tar.zst" }

import pf.Bench
import pf.Fuzz
import pf.Star
import PullTrace
import PullStream

## A stream may outlive any user-provided reservation. The next hint
## after an extra element must be Unknown and stay that way.
valid_hint = |_n, k| k <= 255

generator : Fuzz.Generator(PullTrace.Case)
generator = Fuzz.map2(PullTrace.items, Fuzz.u8, |items, k| { items, hint: Ok(k.to_u64()) })

check! : PullTrace.Case => {}
check! = |case| {
	xs = case.items
	n = xs.len()
	collected = PullStream.collect!(case)
	match case.hint {
		Ok(k) if k < n => {
			shortened = collected.take_first(k)
			if PullTrace.judge(xs, case.hint, shortened, 0, 0) != WrongLength {
				crash "truncation at the reservation went undetected"
			}
			Star.mark!("mutant:stop at hint")
		}
		_ => {}
	}
	PullStream.walk!(case)
}

test! : PullTrace.Case => Fuzz.Outcome
test! = |case| PullTrace.test!(case, valid_hint, check!)

property = Fuzz.target_with!({
	examples: PullTrace.examples.concat([
		PullTrace.example("overestimate", PullTrace.sample, Ok(132)),
		PullTrace.example("empty reservation", [], Ok(127)),
		PullTrace.example("zero reservation", PullTrace.sample, Ok(0)),
		PullTrace.example("one short", PullTrace.sample, Ok(4)),
		PullTrace.example("grow after known prefix", List.repeat("abc", 80), Ok(1)),
		PullTrace.example("maximum reservation", [], Ok(255)),
	]),
	name: "streamCustomBadHint",
	generator,
	test!,
	show: Str.inspect,
}).with_goals(PullTrace.goals.append("overestimate").append("underestimate").append("advance").append("mutant:stop at hint"))

target = Star.suite([
	property,
	Bench.workload!({
		name: "stream collection",
		cases: PullTrace.sizes,
		setup!: |n| PullStream.untraced({ items: List.repeat("abc", n), hint: Ok(1) }),
		run!: Stream.collect!,
		max_growth: Linear,
	}),
])
