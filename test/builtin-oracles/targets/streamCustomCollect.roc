app [target] { pf: platform "https://github.com/lukewilliamboswell/roc-star/releases/download/0.10.0/HvZo5etN2kJru2755g1baLos2sRtLGWk4YAsX8k6Lokp.tar.zst" }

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

## Stream.bounded caps calls to its producer. The cap is not a length: the
## producer may still end the stream first. Every producer call is traced, so
## a stream that reaches its cap must end without one more call.
bounded : PullTrace.Case, U64 -> Stream(PullTrace.Item)
bounded = |case, limit| Stream.bounded(
	0,
	limit,
	|index| {
		Star.mark!("bounded advance")
		match case.items.get(index) {
			Ok(value) => Ok(({ index, value }, index + 1))
			Err(_) => Err(NoMore)
		}
	},
)

bounded_len : U64, U64 -> U64
bounded_len = |n, limit| U64.min(n, limit)

check_bounded! : PullTrace.Case, U64 => {}
check_bounded! = |case, limit| {
	xs = case.items
	n = xs.len()
	stream = bounded(case, limit)
	if Stream.len_if_known(stream) != (if (limit == 0) Ok(0) else Err(Unknown)) {
		crash "bounded stream with limit ${limit.to_str()} reported the wrong length"
	}
	# One call per item, plus the call that reports the end when the
	# producer runs out before the cap.
	calls = if (limit <= n) limit else n + 1
	collected = Star.measure!(
		"bounded collect",
		|| {
			Star.count!("bounded advance", calls)
			Stream.collect!(stream)
		},
	)
	got = collected.value
	if got.len() != bounded_len(n, limit) {
		crash "bounded stream with limit ${limit.to_str()} over ${n.to_str()} items yielded ${got.len().to_str()}"
	}
	for i in (0.U64).until(got.len()) {
		PullTrace.check_item!(xs, i, got.get(i) ?? crash "missing bounded result")
	}
	if limit < n {
		# A producer that ran to its own end would yield every item.
		if bounded_len(n, limit) == n {
			crash "an ignored limit went undetected"
		}
		Star.mark!("mutant:ignored limit")
		Star.mark!("bounded cut short")
	} else if limit == n {
		Star.mark!("bounded exact")
	} else {
		Star.mark!("bounded ended early")
	}
}

check! : PullTrace.Case => {}
check! = |case| {
	n = case.items.len()
	check_bounded!(case, 0)
	check_bounded!(case, n - U64.min(n, 1))
	check_bounded!(case, n)
	check_bounded!(case, n + 1)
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
}).with_goals(PullTrace.goals.concat(["advance", "bounded collect", "bounded cut short", "bounded exact", "bounded ended early", "mutant:ignored limit"]))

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
